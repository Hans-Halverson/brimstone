use crate::{
    if_abrupt_reject_promise, intrinsic_methods, must,
    runtime::{
        Context, EvalResult, Handle, Value,
        abstract_operations::{call, call_object, get_method},
        alloc_error::AllocResult,
        builtin_function::BuiltinFunction,
        collections::BsVecField,
        error::{reference_error, type_error},
        intrinsic_builder::IntrinsicBuilder,
        intrinsics::{
            async_disposable_stack_object::{
                AsyncDisposableStackObject, DisposableResource, DisposableResourceKind,
            },
            async_dispose_resources_generator::AsyncDisposeResourcesGenerator,
            intrinsics::Intrinsic,
            rust_runtime::RuntimeFunction,
        },
        object_value::ObjectValue,
        promise_object::PromiseCapability,
        realm::Realm,
        type_utilities::is_callable,
    },
    runtime_fn,
};

pub struct AsyncDisposableStackPrototype;

impl AsyncDisposableStackPrototype {
    /// Properties of the AsyncDisposableStack Prototype Object (https://tc39.es/ecma262/#sec-properties-of-the-asyncdisposablestack-prototype-object)
    pub fn new(cx: Context, realm: Handle<Realm>) -> AllocResult<Handle<ObjectValue>> {
        let mut builder = IntrinsicBuilder::new_object(cx, realm, Intrinsic::ObjectPrototype)?;

        // Constructor property is added once AsyncDisposableStackConstructor has been created
        intrinsic_methods!(cx, builder, {
            adopt         AsyncDisposableStackPrototype_adopt         (2),
            defer         AsyncDisposableStackPrototype_defer         (1),
            dispose_async AsyncDisposableStackPrototype_dispose_async (0),
            move_         AsyncDisposableStackPrototype_move_         (0),
            use_          AsyncDisposableStackPrototype_use_          (1),
        });

        // get AsyncDisposableStack.prototype.disposed (https://tc39.es/ecma262/#sec-get-asyncdisposablestack.prototype.disposed)
        builder
            .getter(cx.names.disposed(), RuntimeFunction::AsyncDisposableStackPrototype_disposed)?;

        // AsyncDisposableStack.prototype [ @@asyncDispose ] (https://tc39.es/ecma262/#sec-asyncdisposablestack.prototype-%symbol.asyncdispose%)
        builder.alias(cx.names.dispose_async(), cx.symbols.async_dispose())?;

        // AsyncDisposableStack.prototype [ @@toStringTag ] (https://tc39.es/ecma262/#sec-asyncdisposablestack.prototype-%symbol.tostringtag%)
        builder.to_string_tag(cx.names.async_disposable_stack())?;

        builder.build()
    }

    runtime_fn! {
    /// AsyncDisposableStack.prototype.adopt (https://tc39.es/ecma262/#sec-asyncdisposablestack.prototype.adopt)
    fn adopt(cx, this_stack, arguments) {
        let this_stack = this_async_disposable_stack_value(cx, this_stack, "adopt")?;
        error_if_disposed(cx, this_stack, "adopt")?;

        let value = arguments.get(cx, 0);
        let on_dispose = arguments.get(cx, 1);

        if !is_callable(on_dispose) {
            return type_error(
                cx,
                "AsyncDisposableStack.prototype.adopt callback must be a function",
            );
        }

        // Create a closure which invokes the dispose method with the provided value
        let realm = cx.current_realm();
        let mut invoke_dispose = BuiltinFunction::create(
            cx,
            RuntimeFunction::disposable_stack_prototype_adopt_invoke_dispose_method,
            0,
            cx.names.empty_string(),
            realm,
            None,
        )?;

        invoke_dispose.private_element_set(cx, cx.symbols.item1().cast(), on_dispose)?;
        invoke_dispose.private_element_set(cx, cx.symbols.item2().cast(), value)?;

        // Inlined async AddDisposableResource
        this_stack
            .stack_field()
            .maybe_grow_for_push(cx)?
            .push_without_growing(DisposableResource {
                kind: DisposableResourceKind::Async,
                dispose_method: Some(*invoke_dispose),
                resource_value: None,
            });

        Ok(value)
    }}

    runtime_fn! {
    /// AsyncDisposableStack.prototype.defer (https://tc39.es/ecma262/#sec-asyncdisposablestack.prototype.defer)
    fn defer(cx, this_value, arguments) {
        let this_stack = this_async_disposable_stack_value(cx, this_value, "defer")?;
        error_if_disposed(cx, this_stack, "defer")?;

        let on_dispose = arguments.get(cx, 0);
        if !is_callable(on_dispose) {
            return type_error(
                cx,
                "AsyncDisposableStack.prototype.defer callback must be a function",
            );
        }

        // Inlined async AddDisposableResource
        this_stack
            .stack_field()
            .maybe_grow_for_push(cx)?
            .push_without_growing(DisposableResource {
                kind: DisposableResourceKind::Async,
                dispose_method: Some(*on_dispose.as_object()),
                resource_value: None,
            });

        Ok(cx.undefined())
    }}

    runtime_fn! {
    /// AsyncDisposableStack.prototype.disposeAsync (https://tc39.es/ecma262/#sec-asyncdisposablestack.prototype.disposeAsync)
    fn dispose_async(cx, this_value, _) {
        let promise_constructor = cx.get_intrinsic(Intrinsic::PromiseConstructor);
        let capability = must!(PromiseCapability::new(cx, promise_constructor.into()));

        let this_stack_completion =
            this_async_disposable_stack_value(cx, this_value, "disposeAsync");
        let mut this_stack = if_abrupt_reject_promise!(cx, this_stack_completion, capability);

        if this_stack.is_disposed() {
            must!(call_object(cx, capability.resolve(), cx.undefined(), &[cx.undefined()]));
            return Ok(capability.promise().as_value());
        }

        let resources = this_stack.dispose(cx)?;

        AsyncDisposeResourcesGenerator::start(cx, capability, resources)
    }}

    runtime_fn! {
    /// get AsyncDisposableStack.prototype.disposed (https://tc39.es/ecma262/#sec-get-asyncdisposablestack.prototype.disposed)
    fn disposed(cx, this_value, _) {
        let this_stack = this_async_disposable_stack_value(cx, this_value, "disposed")?;
        Ok(cx.bool(this_stack.is_disposed()))
    }}

    runtime_fn! {
    /// AsyncDisposableStack.prototype.move (https://tc39.es/ecma262/#sec-asyncdisposablestack.prototype.move)
    fn move_(cx, this_value, _) {
        let mut this_stack = this_async_disposable_stack_value(cx, this_value, "move")?;
        error_if_disposed(cx, this_stack, "move")?;

        // Dispose this stack and move its resources to a new stack
        let resources = this_stack.dispose(cx)?;
        let new_stack = AsyncDisposableStackObject::new_with_stack(cx, resources)?;

        Ok(new_stack.as_value())
    }}

    runtime_fn! {
    /// AsyncDisposableStack.prototype.use (https://tc39.es/ecma262/#sec-asyncdisposablestack.prototype.use)
    fn use_(cx, this_value, arguments) {
        let this_stack = this_async_disposable_stack_value(cx, this_value, "use")?;
        error_if_disposed(cx, this_stack, "use")?;

        let value = arguments.get(cx, 0);

        // Inlined async AddDisposableResource
        if value.is_nullish() {
            this_stack
                .stack_field()
                .maybe_grow_for_push(cx)?
                .push_without_growing(DisposableResource {
                    kind: DisposableResourceKind::Async,
                    dispose_method: None,
                    resource_value: None,
                });

            return Ok(value);
        }

        if !value.is_object() {
            return type_error(cx, "AsyncDisposableStack.prototype.use value must be an object");
        }

        let Some(dispose_method) = get_async_dispose_method(cx, value)? else {
            return type_error(
                cx,
                "AsyncDisposableStack.prototype.use value must have a dispose method",
            );
        };

        this_stack
            .stack_field()
            .maybe_grow_for_push(cx)?
            .push_without_growing(DisposableResource {
                kind: DisposableResourceKind::Async,
                dispose_method: Some(*dispose_method),
                resource_value: Some(*value.as_object()),
            });

        Ok(value)
    }}
}

fn this_async_disposable_stack_value(
    cx: Context,
    value: Handle<Value>,
    method_name: &str,
) -> EvalResult<Handle<AsyncDisposableStackObject>> {
    if value.is_object() {
        if let Some(stack) = value.as_opt::<AsyncDisposableStackObject>() {
            return Ok(stack);
        }
    }

    type_error(
        cx,
        &format!(
            "AsyncDisposableStack.prototype.{} must be called on an AsyncDisposableStack",
            method_name
        ),
    )
}

fn error_if_disposed(
    cx: Context,
    stack: Handle<AsyncDisposableStackObject>,
    method_name: &str,
) -> EvalResult<()> {
    if stack.is_disposed() {
        return reference_error(
            cx,
            &format!(
                "AsyncDisposableStack.prototype.{} cannot be called on a disposed stack",
                method_name
            ),
        );
    }

    Ok(())
}

/// GetDisposeMethod for async disposable objects
fn get_async_dispose_method(
    cx: Context,
    value: Handle<Value>,
) -> EvalResult<Option<Handle<ObjectValue>>> {
    if let Some(async_dispose_method) = get_method(cx, value, cx.symbols.async_dispose())? {
        return Ok(Some(async_dispose_method));
    }

    let Some(sync_dispose_method) = get_method(cx, value, cx.symbols.dispose())? else {
        return Ok(None);
    };

    // Create a closure which converts a sync dispose method into an async one
    let realm = cx.current_realm();
    let mut async_invoke_sync_method = BuiltinFunction::create(
        cx,
        RuntimeFunction::async_disposable_stack_prototype_async_invoke_sync_dispose_method,
        0,
        cx.names.empty_string(),
        realm,
        None,
    )?;

    async_invoke_sync_method.private_element_set(
        cx,
        cx.symbols.item1().as_symbol(),
        sync_dispose_method.as_value(),
    )?;

    Ok(Some(async_invoke_sync_method))
}

runtime_fn! {
/// Invokes the sync dispose method stored under `item1` as an async operation, returning a promise.
fn async_invoke_sync_dispose_method(cx, this_value, _) {
    let this_function = cx.current_function();

    let sync_dispose_method = this_function
        .private_element_find(cx, cx.symbols.item1().as_symbol())
        .unwrap()
        .value();

    let promise_constructor = cx.get_intrinsic(Intrinsic::PromiseConstructor);
    let capability = must!(PromiseCapability::new(cx, promise_constructor.into()));

    let dispose_completion = call(cx, sync_dispose_method, this_value, &[]);

    if_abrupt_reject_promise!(cx, dispose_completion, capability);

    must!(call_object(cx, capability.resolve(), cx.undefined(), &[cx.undefined()]));

    Ok(capability.promise().as_value())
}}
