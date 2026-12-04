use crate::{
    completion_value, eval_err,
    runtime::{
        Context, EvalResult, Handle, HeapPtr, Value,
        abstract_operations::call_object,
        builtin_generator::{BuiltinGenerator, BuiltinGeneratorCompletion, BuiltinGeneratorState},
        gc::{AnyHeapItem, HeapVisitor},
        intrinsics::{
            async_disposable_stack_object::{DisposableResourceKind, DisposableResourceVec},
            error_object::ErrorObject,
        },
        promise_object::{PromiseCapability, coerce_to_ordinary_promise},
    },
};

#[derive(Clone, Copy, PartialEq)]
enum AwaitKind {
    /// Await the result of a dispose method
    AwaitDisposeResult,
    /// An await before a synchronous dispose operation needed since no other awaits have occurred
    SyncNeedsAwait,
    /// A final await at the end needed since no other awaits have occurred
    FinalNeedsAwait,
}

pub struct AsyncDisposeResourcesState {
    /// Which await the generator is suspended at
    await_kind: AwaitKind,
    /// Stack of resources to be disposed
    stack: HeapPtr<DisposableResourceVec>,
    /// Current index in the stack of resources to be disposed
    current_index: usize,
    /// Flag indicating whether an await is still needed
    needs_await: bool,
    /// Flag indicating that an await has already occurred
    has_awaited: bool,
    /// Completion value to be returned from the entire dispose operation
    result_completion_value: Value,
    /// Whether the result completion represents a throw vs normal completion
    result_completion_is_throw: bool,
}

/// A builtin generator implementing the DisposeResources abstract operation.
pub struct AsyncDisposeResourcesGenerator;

impl AsyncDisposeResourcesGenerator {
    /// Start a new call to the async DisposeResources generator function.
    pub fn start(
        cx: Context,
        capability: Handle<PromiseCapability>,
        stack: Handle<DisposableResourceVec>,
    ) -> EvalResult<Handle<Value>> {
        let start_completion = Self::start_impl(cx, capability, stack);
        BuiltinGenerator::handle_async_function_completion(cx, capability, start_completion)
    }

    /// Resume a paused async DisposeResources generator function at a particular await point.
    ///
    /// Resumed with a completion that is the result of the await.
    pub fn resume(
        cx: Context,
        capability: Handle<PromiseCapability>,
        await_completion: EvalResult<Handle<Value>>,
        state: &AsyncDisposeResourcesState,
    ) -> EvalResult<Handle<Value>> {
        let resume_completion = Self::resume_impl(cx, capability, await_completion, state);
        BuiltinGenerator::handle_async_function_completion(cx, capability, resume_completion)
    }

    fn start_impl(
        cx: Context,
        capability: Handle<PromiseCapability>,
        stack: Handle<DisposableResourceVec>,
    ) -> EvalResult<BuiltinGeneratorCompletion> {
        Self::dispose_loop(
            cx,
            capability,
            /* await_dispose_result_completion */ None,
            stack,
            /* current_index */ stack.len().saturating_sub(1),
            /* needs_await */ false,
            /* has_awaited */ false,
            /* result_completion_value */ cx.undefined(),
            /* result_completion_is_throw */ false,
        )
    }

    pub fn resume_impl(
        cx: Context,
        capability: Handle<PromiseCapability>,
        await_completion: EvalResult<Handle<Value>>,
        state: &AsyncDisposeResourcesState,
    ) -> EvalResult<BuiltinGeneratorCompletion> {
        match state.await_kind {
            AwaitKind::AwaitDisposeResult => Self::dispose_loop(
                cx,
                capability,
                Some(await_completion),
                state.stack.to_handle(),
                state.current_index,
                state.needs_await,
                state.has_awaited,
                state.result_completion_value.to_handle(cx),
                state.result_completion_is_throw,
            ),
            AwaitKind::SyncNeedsAwait => Self::dispose_loop(
                cx,
                capability,
                /* await_dispose_result_completion */ None,
                state.stack.to_handle(),
                state.current_index,
                state.needs_await,
                state.has_awaited,
                state.result_completion_value.to_handle(cx),
                state.result_completion_is_throw,
            ),
            AwaitKind::FinalNeedsAwait => Self::return_result_completion(
                state.result_completion_value.to_handle(cx),
                state.result_completion_is_throw,
            ),
        }
    }

    /// The primary dispose loop that can be entered either at the start or when resuming after an
    /// await within the loop.
    fn dispose_loop(
        cx: Context,
        capability: Handle<PromiseCapability>,
        mut await_dispose_result_completion: Option<EvalResult<Handle<Value>>>,
        stack: Handle<DisposableResourceVec>,
        mut current_index: usize,
        mut needs_await: bool,
        mut has_awaited: bool,
        mut result_completion_value: Handle<Value>,
        mut result_completion_is_throw: bool,
    ) -> EvalResult<BuiltinGeneratorCompletion> {
        loop {
            // Skip directly to using the dispose completion if this is the first loop iteration
            // after a dispose method was called and then awaited.
            let dispose_completion = if let Some(completion) = await_dispose_result_completion {
                await_dispose_result_completion = None;
                completion
            } else {
                // Bounds check required to catch the empty stack case
                if current_index >= stack.len() {
                    break;
                }

                let resource = stack.as_slice()[current_index];

                let resource_kind = resource.kind;
                let dispose_method = resource.dispose_method.map(|m| m.to_handle());
                let resource_value = resource.resource_value.map(|v| v.to_handle());

                // If a sync dispose is needed and there is a pending await, perform it now
                if resource_kind == DisposableResourceKind::Sync && needs_await && !has_awaited {
                    // Note that this avoids re-entering this block when resumed
                    needs_await = false;

                    return Self::await_(cx, capability, cx.undefined(), || {
                        AsyncDisposeResourcesState {
                            await_kind: AwaitKind::SyncNeedsAwait,
                            current_index,
                            stack: *stack,
                            needs_await,
                            has_awaited,
                            result_completion_value: *result_completion_value,
                            result_completion_is_throw,
                        }
                    });
                }

                let Some(dispose_method) = dispose_method else {
                    // If there is no dispose method to call we must mark that an await is needed
                    // and skip to the next resource in the stack.
                    needs_await = true;

                    if current_index == 0 {
                        break;
                    }

                    current_index -= 1;
                    continue;
                };

                // Call the dispose method with the resource value
                let receiver = resource_value.map_or(cx.undefined(), |v| v.as_value());
                let dispose_completion = call_object(cx, dispose_method, receiver, &[]);

                // An async dispose must await the result of the dispose method
                if let Ok(dispose_completion_value) = dispose_completion
                    && resource_kind == DisposableResourceKind::Async
                {
                    has_awaited = true;

                    let await_completion =
                        Self::await_(cx, capability, dispose_completion_value, || {
                            AsyncDisposeResourcesState {
                                await_kind: AwaitKind::AwaitDisposeResult,
                                current_index,
                                stack: *stack,
                                needs_await,
                                has_awaited,
                                result_completion_value: *result_completion_value,
                                result_completion_is_throw,
                            }
                        });

                    match completion_value!(await_completion) {
                        Ok(suspended_builtin) => return Ok(suspended_builtin),
                        Err(error) => eval_err!(error),
                    }
                } else {
                    dispose_completion
                }
            };

            if let Err(error_value) = completion_value!(dispose_completion) {
                if result_completion_is_throw {
                    // If there was a previous error wrap in a SuppressedError object
                    let suppressed_error =
                        ErrorObject::new_suppressed(cx, error_value, result_completion_value)?;
                    result_completion_value = suppressed_error.as_value();
                } else {
                    // If this is the first error store it to be returned
                    result_completion_value = error_value;
                    result_completion_is_throw = true;
                }
            }

            if current_index == 0 {
                break;
            }

            current_index -= 1;
        }

        // Perform a final await if needed
        if needs_await && !has_awaited {
            return Self::await_(cx, capability, cx.undefined(), || AsyncDisposeResourcesState {
                await_kind: AwaitKind::FinalNeedsAwait,
                current_index,
                stack: *stack,
                needs_await,
                has_awaited,
                result_completion_value: *result_completion_value,
                result_completion_is_throw,
            });
        }

        Self::return_result_completion(result_completion_value, result_completion_is_throw)
    }

    /// Build and return the result completion for the DisposeResources operation
    fn return_result_completion(
        result_completion_value: Handle<Value>,
        result_completion_is_throw: bool,
    ) -> EvalResult<BuiltinGeneratorCompletion> {
        if result_completion_is_throw {
            return eval_err!(result_completion_value);
        }

        Ok(BuiltinGeneratorCompletion::Returned(result_completion_value))
    }

    /// Perform an await on the provided value.
    ///
    /// The paused generator state is created via a callback.
    #[inline]
    fn await_(
        cx: Context,
        capability: Handle<PromiseCapability>,
        value: Handle<Value>,
        create_state_fn: impl FnOnce() -> AsyncDisposeResourcesState,
    ) -> EvalResult<BuiltinGeneratorCompletion> {
        let mut value_promise = coerce_to_ordinary_promise(cx, value)?;

        let generator =
            BuiltinGenerator::new(cx, || BuiltinGeneratorState::AsyncDisposeResources {
                capability: *capability,
                state: create_state_fn(),
            })?;

        let any_generator = generator.cast::<AnyHeapItem>();
        value_promise.add_await_reaction(cx, any_generator)?;

        Ok(BuiltinGeneratorCompletion::Suspended)
    }
}

impl AsyncDisposeResourcesState {
    pub fn visit_pointers(&mut self, visitor: &mut impl HeapVisitor) {
        visitor.visit_pointer(&mut self.stack);
        visitor.visit_value(&mut self.result_completion_value);
    }
}
