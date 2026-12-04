use crate::{
    if_abrupt_reject_promise, must,
    runtime::{
        Context, Handle,
        abstract_operations::{call_object, get_method},
        alloc_error::AllocResult,
        builtin_function::BuiltinFunction,
        intrinsic_builder::IntrinsicBuilder,
        intrinsics::{
            intrinsics::Intrinsic, promise_prototype::perform_promise_then,
            rust_runtime::RuntimeFunction,
        },
        object_value::ObjectValue,
        promise_object::{PromiseCapability, coerce_to_ordinary_promise},
        realm::Realm,
    },
    runtime_fn,
};

/// The %AsyncIteratorPrototype% Object (https://tc39.es/ecma262/#sec-asynciteratorprototype)
pub struct AsyncIteratorPrototype;

impl AsyncIteratorPrototype {
    pub fn new(cx: Context, realm: Handle<Realm>) -> AllocResult<Handle<ObjectValue>> {
        let mut builder = IntrinsicBuilder::new_object(cx, realm, Intrinsic::ObjectPrototype)?;

        // %AsyncIteratorPrototype% [ @@asyncDispose ] (https://tc39.es/ecma262/#sec-%asynciteratorprototype%-%symbol.asyncdispose%)
        builder.method(
            cx.symbols.async_dispose(),
            RuntimeFunction::AsyncIteratorPrototype_asyncDispose,
            0,
        )?;

        // %AsyncIteratorPrototype% [ @@asyncIterator ] (https://tc39.es/ecma262/#sec-%asynciteratorprototype%-%symbol.asynciterator%)
        builder.method(cx.symbols.async_iterator(), RuntimeFunction::ReturnThis, 0)?;

        builder.build()
    }

    runtime_fn! {
    /// %AsyncIteratorPrototype% [ @@asyncDispose ] (https://tc39.es/ecma262/#sec-%asynciteratorprototype%-%symbol.asyncdispose%)
    fn async_dispose(cx, this_value, _) {
        let promise_constructor = cx.get_intrinsic(Intrinsic::PromiseConstructor);
        let capability = must!(PromiseCapability::new(cx, promise_constructor.into()));

        let return_method_completion = get_method(cx, this_value, cx.names.return_());
        let return_method = if_abrupt_reject_promise!(cx, return_method_completion, capability);

        let Some(return_method) = return_method else {
            must!(call_object(cx, capability.resolve(), cx.undefined(), &[cx.undefined()]));
            return Ok(capability.promise().as_value());
        };

        let return_completion = call_object(cx, return_method, this_value, &[]);
        let return_result = if_abrupt_reject_promise!(cx, return_completion, capability);

        let wrapped_result_completion = coerce_to_ordinary_promise(cx, return_result);
        let wrapped_result = if_abrupt_reject_promise!(cx, wrapped_result_completion, capability);

        let on_fulfilled = BuiltinFunction::create(
            cx,
            RuntimeFunction::ReturnUndefined,
            1,
            cx.names.empty_string(),
            cx.current_realm(),
            None,
        )?;

        perform_promise_then(
            cx,
            wrapped_result,
            on_fulfilled.as_value(),
            cx.undefined(),
            Some(capability),
        )?;

        Ok(capability.promise().as_value())
    }}
}
