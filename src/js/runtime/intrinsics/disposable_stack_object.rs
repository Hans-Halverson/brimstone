use crate::{
    completion_value, extend_object,
    runtime::{
        Context, HeapPtr, Value,
        abstract_operations::call_object,
        alloc_error::AllocResult,
        collections::{BsVecField, VecInstance},
        eval_result::EvalResult,
        gc::{Handle, HeapItem, HeapVisitor},
        intrinsics::{
            async_disposable_stack_object::{DisposableResourceKind, DisposableResourceVec},
            error_object::ErrorObject,
            intrinsics::Intrinsic,
        },
        object_value::ObjectValue,
        ordinary_object::ObjectBuilder,
    },
};

extend_object! {
    /// DisposableStack Objects (https://tc39.es/ecma262/#sec-disposablestack-objects)
    pub struct DisposableStackObject {
        /// Whether this stack has already been disposed
        is_disposed: bool,
        /// Ordered list of resources to be disposed when this stack is disposed. All resources are
        /// guaranteed to have synchronous disposal.
        stack: HeapPtr<DisposableResourceVec>,
    }
}

impl DisposableStackObject {
    pub fn new_from_constructor(
        cx: Context,
        constructor: Handle<ObjectValue>,
    ) -> EvalResult<Handle<DisposableStackObject>> {
        let stack = DisposableResourceVec::new_initial(cx)?.to_handle();

        let mut object = ObjectBuilder::<DisposableStackObject>::new(cx)
            .constructor_proto(constructor, Intrinsic::DisposableStackPrototype)?
            .build()?;

        object.is_disposed = false;
        object.stack = *stack;

        Ok(object.to_handle())
    }

    pub fn new_with_stack(
        cx: Context,
        stack: Handle<DisposableResourceVec>,
    ) -> EvalResult<Handle<DisposableStackObject>> {
        let mut object = ObjectBuilder::<DisposableStackObject>::new(cx)
            .intrinsic_proto(Intrinsic::DisposableStackPrototype)
            .build()?;

        object.is_disposed = false;
        object.stack = *stack;

        Ok(object.to_handle())
    }

    pub fn is_disposed(&self) -> bool {
        self.is_disposed
    }

    fn set_is_disposed(&mut self, is_disposed: bool) {
        self.is_disposed = is_disposed;
    }

    pub fn stack(&self) -> Handle<DisposableResourceVec> {
        self.stack.to_handle()
    }

    fn set_stack(&mut self, stack: HeapPtr<DisposableResourceVec>) {
        self.stack = stack;
    }
}

impl Handle<DisposableStackObject> {
    pub fn stack_field(&self) -> DisposableStackResourceVecField {
        DisposableStackResourceVecField(*self)
    }

    /// Mark the stack disposed and clear its resources, returning the previous stack.
    pub fn dispose(&mut self, cx: Context) -> AllocResult<Handle<DisposableResourceVec>> {
        let stack = self.stack();
        let empty_vec = DisposableResourceVec::new(cx, 0)?.to_handle();

        self.set_is_disposed(true);
        self.set_stack(*empty_vec);

        Ok(stack)
    }
}

impl HeapItem for DisposableStackObject {
    fn byte_size(stack_object: HeapPtr<Self>) -> usize {
        stack_object.object_byte_size()
    }

    fn visit_pointers(mut stack_object: HeapPtr<Self>, visitor: &mut impl HeapVisitor) {
        stack_object.visit_object_pointers(visitor);
        visitor.visit_pointer(&mut stack_object.stack);
    }
}

pub struct DisposableStackResourceVecField(Handle<DisposableStackObject>);

impl BsVecField<DisposableResourceVec> for DisposableStackResourceVecField {
    fn get(&self) -> HeapPtr<DisposableResourceVec> {
        self.0.stack
    }

    fn set_new(
        &mut self,
        cx: Context,
        capacity: usize,
    ) -> AllocResult<HeapPtr<DisposableResourceVec>> {
        let new_vec = DisposableResourceVec::new(cx, capacity)?;
        self.0.stack = new_vec;
        Ok(new_vec)
    }
}

/// DisposeResources (https://tc39.es/ecma262/#sec-disposeresources) for a stack that only contains
/// resources with synchronous disposal.
///
/// Takes the error of the initial completion if it was a throw, and returns the resulting error
/// only if a dispose method threw.
pub fn sync_dispose_resources(
    cx: Context,
    stack: Handle<DisposableResourceVec>,
    initial_error: Option<Handle<Value>>,
) -> EvalResult<Option<Handle<Value>>> {
    let mut result_error = None;

    for i in (0..stack.len()).rev() {
        let resource = stack.as_slice()[i];

        // Synchronous resources are guaranteed to have a dispose method
        debug_assert!(resource.kind == DisposableResourceKind::Sync);
        let method = resource.dispose_method.unwrap().to_handle();

        let receiver = resource
            .resource_value
            .map_or(cx.undefined(), |v| v.to_handle().as_value());

        if let Err(error) = completion_value!(call_object(cx, method, receiver, &[])) {
            if let Some(prev_error) = result_error.or(initial_error) {
                // If there was a previous error wrap in a SuppressedError object
                let suppressed_error = ErrorObject::new_suppressed(cx, error, prev_error)?;
                result_error = Some(suppressed_error.as_value());
            } else {
                // If this is the first error store it to be returned
                result_error = Some(error);
            }
        }
    }

    Ok(result_error)
}
