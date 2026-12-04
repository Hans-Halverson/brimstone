use crate::{
    runtime::{
        Context, Handle,
        alloc_error::AllocResult,
        error::type_error,
        intrinsic_builder::IntrinsicBuilder,
        intrinsics::{
            async_disposable_stack_object::AsyncDisposableStackObject, intrinsics::Intrinsic,
            rust_runtime::RuntimeFunction,
        },
        object_value::ObjectValue,
        realm::Realm,
    },
    runtime_fn,
};

pub struct AsyncDisposableStackConstructor;

impl AsyncDisposableStackConstructor {
    /// Properties of the AsyncDisposableStack Constructor (https://tc39.es/ecma262/#sec-properties-of-the-asyncdisposablestack-constructor)
    pub fn new(cx: Context, realm: Handle<Realm>) -> AllocResult<Handle<ObjectValue>> {
        let mut builder = IntrinsicBuilder::constructor(
            cx,
            realm,
            RuntimeFunction::AsyncDisposableStackConstructor_construct,
            0,
            cx.names.async_disposable_stack(),
            Intrinsic::FunctionPrototype,
        )?;

        builder.prototype(Intrinsic::AsyncDisposableStackPrototype)?;

        builder.build()
    }

    runtime_fn! {
    /// AsyncDisposableStack (https://tc39.es/ecma262/#sec-asyncdisposablestack)
    fn construct(cx, _, _) {
        match cx.current_new_target() {
            None => type_error(cx, "AsyncDisposableStack constructor must be called with new"),
            Some(new_target) => {
                Ok(AsyncDisposableStackObject::new_from_constructor(cx, new_target)?.as_value())
            }
        }
    }}
}
