use crate::{
    extend_object, impl_vec_instance,
    runtime::{
        Context, HeapPtr,
        alloc_error::AllocResult,
        collections::{BsVecField, VecInstance},
        eval_result::EvalResult,
        gc::{Handle, HeapItem, HeapVisitor},
        intrinsics::intrinsics::Intrinsic,
        object_value::ObjectValue,
        ordinary_object::ObjectBuilder,
    },
};

extend_object! {
    /// DisposableStack Objects (https://tc39.es/ecma262/#sec-disposablestack-objects)
    pub struct DisposableStackObject {
        /// Whether this stack has already been disposed
        is_disposed: bool,
        /// Ordered list of resources to be disposed when this stack is disposed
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
    pub fn stack_field(&self) -> DisposableResourceVecField {
        DisposableResourceVecField(*self)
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
    fn byte_size(disposable_stack_object: HeapPtr<Self>) -> usize {
        disposable_stack_object.object_byte_size()
    }

    fn visit_pointers(mut disposable_stack_object: HeapPtr<Self>, visitor: &mut impl HeapVisitor) {
        disposable_stack_object.visit_object_pointers(visitor);
        visitor.visit_pointer(&mut disposable_stack_object.stack);
    }
}

/// DisposableResource Record (https://tc39.es/ecma262/#sec-disposableresource-records)
#[derive(Clone, Copy)]
pub struct DisposableResource {
    /// A function that will be called when the resource is disposed
    pub dispose_method: HeapPtr<ObjectValue>,
    /// The value to be disposed
    pub resource_value: Option<HeapPtr<ObjectValue>>,
}

impl DisposableResource {
    fn visit_pointers(&mut self, visitor: &mut impl HeapVisitor) {
        visitor.visit_pointer(&mut self.dispose_method);
        visitor.visit_pointer_opt(&mut self.resource_value);
    }
}

impl_vec_instance!(DisposableResourceVec, DisposableResource);

impl HeapItem for DisposableResourceVec {
    fn byte_size(vec: HeapPtr<Self>) -> usize {
        Self::calculate_size_in_bytes(vec.capacity())
    }

    fn visit_pointers(mut vec: HeapPtr<Self>, visitor: &mut impl HeapVisitor) {
        vec.visit_vec_pointers(visitor);

        for resource in vec.as_mut_slice() {
            resource.visit_pointers(visitor);
        }
    }
}

pub struct DisposableResourceVecField(Handle<DisposableStackObject>);

impl BsVecField<DisposableResourceVec> for DisposableResourceVecField {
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
