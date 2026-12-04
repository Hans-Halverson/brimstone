use crate::{
    runtime::{
        Context, Handle,
        alloc_error::AllocResult,
        error::type_error,
        intrinsic_builder::IntrinsicBuilder,
        intrinsics::{
            disposable_stack_object::DisposableStackObject, intrinsics::Intrinsic,
            rust_runtime::RuntimeFunction,
        },
        object_value::ObjectValue,
        realm::Realm,
    },
    runtime_fn,
};

pub struct DisposableStackConstructor;

impl DisposableStackConstructor {
    /// Properties of the DisposableStack Constructor (https://tc39.es/ecma262/#sec-properties-of-the-disposablestack-constructor)
    pub fn new(cx: Context, realm: Handle<Realm>) -> AllocResult<Handle<ObjectValue>> {
        let mut builder = IntrinsicBuilder::constructor(
            cx,
            realm,
            RuntimeFunction::DisposableStackConstructor_construct,
            0,
            cx.names.disposable_stack(),
            Intrinsic::FunctionPrototype,
        )?;

        builder.prototype(Intrinsic::DisposableStackPrototype)?;

        builder.build()
    }

    runtime_fn! {
    /// DisposableStack (https://tc39.es/ecma262/#sec-disposablestack)
    fn construct(cx, _, _) {
        match cx.current_new_target() {
            None => type_error(cx, "DisposableStack constructor must be called with new"),
            Some(new_target) => {
                Ok(DisposableStackObject::new_from_constructor(cx, new_target)?.as_value())
            }
        }
    }}
}
