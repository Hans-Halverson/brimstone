use crate::{
    runtime::{
        Context, Handle,
        abstract_operations::create_non_enumerable_data_property_or_throw,
        alloc_error::AllocResult,
        intrinsic_builder::IntrinsicBuilder,
        intrinsics::{
            error_object::ErrorObject, intrinsics::Intrinsic, rust_runtime::RuntimeFunction,
        },
        object_value::ObjectValue,
        realm::Realm,
        type_utilities::to_string,
    },
    runtime_fn,
};

pub struct SuppressedErrorConstructor;

impl SuppressedErrorConstructor {
    /// Properties of the SuppressedError Constructor (https://tc39.es/ecma262/#sec-properties-of-the-suppressederror-constructor)
    pub fn new(cx: Context, realm: Handle<Realm>) -> AllocResult<Handle<ObjectValue>> {
        let mut builder = IntrinsicBuilder::constructor(
            cx,
            realm,
            RuntimeFunction::SuppressedErrorConstructor_construct,
            3,
            cx.names.suppressed_error(),
            Intrinsic::ErrorConstructor,
        )?;

        builder.prototype(Intrinsic::SuppressedErrorPrototype)?;

        builder.build()
    }

    runtime_fn! {
    /// SuppressedError (https://tc39.es/ecma262/#sec-suppressederror)
    fn construct(cx, _, arguments) {
        let new_target = if let Some(new_target) = cx.current_new_target() {
            new_target
        } else {
            cx.current_function()
        };

        let object = ErrorObject::new_from_constructor(
            cx,
            new_target,
            Intrinsic::SuppressedErrorPrototype,
            /* skip_current_frame */ true,
        )?;

        let error = arguments.get(cx, 0);
        let suppressed = arguments.get(cx, 1);
        let message = arguments.get(cx, 2);

        if !message.is_undefined() {
            let message_string = to_string(cx, message)?;
            create_non_enumerable_data_property_or_throw(
                cx,
                object.into(),
                cx.names.message(),
                message_string.into(),
            )?;
        }

        create_non_enumerable_data_property_or_throw(cx, object.into(), cx.names.error_(), error)?;
        create_non_enumerable_data_property_or_throw(
            cx,
            object.into(),
            cx.names.suppressed(),
            suppressed,
        )?;

        Ok(object.as_value())
    }}
}
