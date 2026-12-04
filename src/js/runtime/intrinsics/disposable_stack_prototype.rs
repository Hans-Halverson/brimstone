use crate::{
    completion_value, eval_err, intrinsic_methods,
    runtime::{
        Context, EvalResult, Handle, Value,
        abstract_operations::{
            call, call_object, create_non_enumerable_data_property_or_throw, get_method,
        },
        alloc_error::AllocResult,
        builtin_function::BuiltinFunction,
        collections::BsVecField,
        error::{reference_error, type_error},
        intrinsic_builder::IntrinsicBuilder,
        intrinsics::{
            disposable_stack_object::{DisposableResource, DisposableStackObject},
            intrinsics::Intrinsic,
            rust_runtime::RuntimeFunction,
        },
        object_value::ObjectValue,
        ordinary_object::ordinary_object_create,
        realm::Realm,
        type_utilities::is_callable,
    },
    runtime_fn,
};

pub struct DisposableStackPrototype;

impl DisposableStackPrototype {
    /// Properties of the DisposableStack Prototype Object (https://tc39.es/ecma262/#sec-properties-of-the-disposablestack-prototype-object)
    pub fn new(cx: Context, realm: Handle<Realm>) -> AllocResult<Handle<ObjectValue>> {
        let mut builder = IntrinsicBuilder::new_object(cx, realm, Intrinsic::ObjectPrototype)?;

        // Constructor property is added once DisposableStackConstructor has been created
        intrinsic_methods!(cx, builder, {
            adopt   DisposableStackPrototype_adopt   (2),
            defer   DisposableStackPrototype_defer   (1),
            dispose DisposableStackPrototype_dispose (0),
            move_   DisposableStackPrototype_move_   (0),
            use_    DisposableStackPrototype_use_    (1),
        });

        // get DisposableStack.prototype.disposed (https://tc39.es/ecma262/#sec-get-disposablestack.prototype.disposed)
        builder.getter(cx.names.disposed(), RuntimeFunction::DisposableStackPrototype_disposed)?;

        // DisposableStack.prototype [ @@dispose ] (https://tc39.es/ecma262/#sec-disposablestack.prototype-%symbol.dispose%)
        builder.alias(cx.names.dispose(), cx.symbols.dispose())?;

        // DisposableStack.prototype [ @@toStringTag ] (https://tc39.es/ecma262/#sec-disposablestack.prototype-%symbol.tostringtag%)
        builder.to_string_tag(cx.names.disposable_stack())?;

        builder.build()
    }

    runtime_fn! {
    /// DisposableStack.prototype.adopt (https://tc39.es/ecma262/#sec-disposablestack.prototype.adopt)
    fn adopt(cx, this_value, arguments) {
        let this_stack = this_disposable_stack_value(cx, this_value, "adopt")?;
        error_if_disposed(cx, this_stack, "adopt")?;

        let value = arguments.get(cx, 0);
        let on_dispose = arguments.get(cx, 1);

        if !is_callable(on_dispose) {
            return type_error(cx, "DisposableStack.prototype.adopt callback must be a function");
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

        // Inlined sync AddDisposableResource
        this_stack
            .stack_field()
            .maybe_grow_for_push(cx)?
            .push_without_growing(DisposableResource {
                dispose_method: *invoke_dispose,
                resource_value: None,
            });

        Ok(value)
    }}

    runtime_fn! {
    /// DisposableStack.prototype.defer (https://tc39.es/ecma262/#sec-disposablestack.prototype.defer)
    fn defer(cx, this_value, arguments) {
        let this_stack = this_disposable_stack_value(cx, this_value, "defer")?;
        error_if_disposed(cx, this_stack, "defer")?;

        let on_dispose = arguments.get(cx, 0);
        if !is_callable(on_dispose) {
            return type_error(cx, "DisposableStack.prototype.defer callback must be a function");
        }

        // Inlined sync AddDisposableResource
        this_stack
            .stack_field()
            .maybe_grow_for_push(cx)?
            .push_without_growing(DisposableResource {
                dispose_method: *on_dispose.as_object(),
                resource_value: None,
            });

        Ok(cx.undefined())
    }}

    runtime_fn! {
    /// DisposableStack.prototype.dispose (https://tc39.es/ecma262/#sec-disposablestack.prototype.dispose)
    fn dispose(cx, this_value, _) {
        let mut this_stack = this_disposable_stack_value(cx, this_value, "dispose")?;

        if this_stack.is_disposed() {
            return Ok(cx.undefined());
        }

        let resources = this_stack.dispose(cx)?;

        // Inlined sync DisposeResources
        let mut result_completion = Ok(cx.undefined());

        for i in (0..resources.len()).rev() {
            let resource = resources.as_slice()[i];
            let method = resource.dispose_method.to_handle();
            let receiver = resource
                .resource_value
                .map_or(cx.undefined(), |v| v.to_handle().as_value());

            if let Err(error) = completion_value!(call_object(cx, method, receiver, &[])) {
                if let Err(prev_error) = completion_value!(result_completion) {
                    // If there was a previous error wrap in a SuppressedError object
                    // TODO: Use the SuppressedError constructor
                    let suppressed_error = ordinary_object_create(cx)?;
                    create_non_enumerable_data_property_or_throw(
                        cx,
                        suppressed_error,
                        cx.names.error(),
                        error,
                    )?;
                    create_non_enumerable_data_property_or_throw(
                        cx,
                        suppressed_error,
                        cx.names.suppressed(),
                        prev_error,
                    )?;

                    result_completion = eval_err!(suppressed_error.as_value());
                } else {
                    // If this is the first error store it to be returned
                    result_completion = eval_err!(error);
                }
            }
        }

        result_completion
    }}

    runtime_fn! {
    /// get DisposableStack.prototype.disposed (https://tc39.es/ecma262/#sec-get-disposablestack.prototype.disposed)
    fn disposed(cx, this_value, _) {
        let this_stack = this_disposable_stack_value(cx, this_value, "disposed")?;
        Ok(cx.bool(this_stack.is_disposed()))
    }}

    runtime_fn! {
    /// DisposableStack.prototype.move (https://tc39.es/ecma262/#sec-disposablestack.prototype.move)
    fn move_(cx, this_value, _) {
        let mut this_stack = this_disposable_stack_value(cx, this_value, "move")?;
        error_if_disposed(cx, this_stack, "move")?;

        // Dispose this stack and move its resources to a new stack
        let resources = this_stack.dispose(cx)?;
        let new_stack = DisposableStackObject::new_with_stack(cx, resources)?;

        Ok(new_stack.as_value())
    }}

    runtime_fn! {
    /// DisposableStack.prototype.use (https://tc39.es/ecma262/#sec-disposablestack.prototype.use)
    fn use_(cx, this_value, arguments) {
        let this_stack = this_disposable_stack_value(cx, this_value, "use")?;
        error_if_disposed(cx, this_stack, "use")?;

        let value = arguments.get(cx, 0);

        // Inlined sync AddDisposableResource
        if value.is_nullish() {
            return Ok(value);
        }

        // Inlined sync GetDisposeMethod
        if !value.is_object() {
            return type_error(cx, "DisposableStack.prototype.use value must be an object");
        }

        let Some(dispose_method) = get_method(cx, value, cx.symbols.dispose())? else {
            return type_error(
                cx,
                "DisposableStack.prototype.use value must have a dispose method",
            );
        };

        this_stack
            .stack_field()
            .maybe_grow_for_push(cx)?
            .push_without_growing(DisposableResource {
                dispose_method: *dispose_method,
                resource_value: Some(*value.as_object()),
            });

        Ok(value)
    }}
}

fn this_disposable_stack_value(
    cx: Context,
    value: Handle<Value>,
    method_name: &str,
) -> EvalResult<Handle<DisposableStackObject>> {
    if value.is_object() {
        if let Some(stack) = value.as_opt::<DisposableStackObject>() {
            return Ok(stack);
        }
    }

    type_error(
        cx,
        &format!("DisposableStack.prototype.{} must be called on a DisposableStack", method_name),
    )
}

fn error_if_disposed(
    cx: Context,
    stack: Handle<DisposableStackObject>,
    method_name: &str,
) -> EvalResult<()> {
    if stack.is_disposed() {
        return reference_error(
            cx,
            &format!(
                "DisposableStack.prototype.{} cannot be called on a disposed stack",
                method_name
            ),
        );
    }

    Ok(())
}

runtime_fn! {
/// Invokes the dispose method stored under `item1` with the argument stored under `item2`.
fn adopt_invoke_dispose_method(cx, _, _) {
    let this_function = cx.current_function();

    let dispose_method = this_function
        .private_element_find(cx, cx.symbols.item1().as_symbol())
        .unwrap()
        .value();
    let argument = this_function
        .private_element_find(cx, cx.symbols.item2().as_symbol())
        .unwrap()
        .value();

    call(cx, dispose_method, cx.undefined(), &[argument])
}}
