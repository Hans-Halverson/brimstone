use crate::{
    extend_object, impl_vec_instance,
    runtime::{
        Context, EvalResult, Handle, HeapPtr,
        alloc_error::AllocResult,
        collections::{BsVecField, VecInstance},
        gc::{HeapItem, HeapVisitor},
        intrinsics::intrinsics::Intrinsic,
        object_value::ObjectValue,
        ordinary_object::ObjectBuilder,
    },
};

extend_object! {
    /// AsyncDisposableStack Objects (https://tc39.es/ecma262/#sec-asyncdisposablestack-objects)
    pub struct AsyncDisposableStackObject {
        /// Whether this stack has already been disposed
        is_disposed: bool,
        /// Ordered list of resources to be disposed when this stack is disposed. All resources in
        /// an AsyncDisposableStack have the async-dispose hint.
        stack: HeapPtr<DisposableResourceVec>,
    }
}

impl AsyncDisposableStackObject {
    pub fn new_from_constructor(
        cx: Context,
        constructor: Handle<ObjectValue>,
    ) -> EvalResult<Handle<AsyncDisposableStackObject>> {
        let stack = DisposableResourceVec::new_initial(cx)?.to_handle();

        let mut object = ObjectBuilder::<AsyncDisposableStackObject>::new(cx)
            .constructor_proto(constructor, Intrinsic::AsyncDisposableStackPrototype)?
            .build()?;

        object.is_disposed = false;
        object.stack = *stack;

        Ok(object.to_handle())
    }

    pub fn new_with_stack(
        cx: Context,
        stack: Handle<DisposableResourceVec>,
    ) -> EvalResult<Handle<AsyncDisposableStackObject>> {
        let mut object = ObjectBuilder::<AsyncDisposableStackObject>::new(cx)
            .intrinsic_proto(Intrinsic::AsyncDisposableStackPrototype)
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

impl Handle<AsyncDisposableStackObject> {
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

impl HeapItem for AsyncDisposableStackObject {
    fn byte_size(stack_object: HeapPtr<Self>) -> usize {
        stack_object.object_byte_size()
    }

    fn visit_pointers(mut stack_object: HeapPtr<Self>, visitor: &mut impl HeapVisitor) {
        stack_object.visit_object_pointers(visitor);
        visitor.visit_pointer(&mut stack_object.stack);
    }
}

/// DisposableResource Record (https://tc39.es/ecma262/#sec-disposableresource-records)
#[derive(Clone, Copy)]
pub struct DisposableResource {
    /// A function that will be called when the resource is disposed
    pub dispose_method: Option<HeapPtr<ObjectValue>>,
    /// The value to be disposed
    pub resource_value: Option<HeapPtr<ObjectValue>>,
    /// Whether the resource is disposed synchronously or asynchronously
    pub kind: DisposableResourceKind,
}

#[derive(Clone, Copy, PartialEq)]
pub enum DisposableResourceKind {
    Sync,
    Async,
}

impl DisposableResource {
    pub fn visit_pointers(&mut self, visitor: &mut impl HeapVisitor) {
        visitor.visit_pointer_opt(&mut self.dispose_method);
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

pub struct DisposableResourceVecField(Handle<AsyncDisposableStackObject>);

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
