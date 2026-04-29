use super::*;

pub(crate) fn check_and_bind(ctx: &mut Ctx, env: &mut Env, p: Pattern, v: Value, mut v_type: Value) -> Result<(), ElaborationError> {
    match p {
        Pattern::Ignore => {
            let t = quote(ctx, env, v)?;
            check(ctx, env, t, v_type)?;

            Ok(())
        },
        Pattern::EmptyTuple => {
            let t = quote(ctx, env, v)?;
            check(ctx, env, t, Value::Unit);

            Ok(())
        },
        Pattern::Annotation(p_inner, annotated_type) => {
            let annotated_type_t = check(ctx, env, *annotated_type, Value::Type)?;
            let mut annotated_type_v = evaluate(ctx, env, annotated_type_t)?.value;
            if equal(ctx, env, &mut v_type, &mut annotated_type_v) {
                check_and_bind(ctx, env, *p_inner, v, annotated_type_v)
            }
            else {
                Err(ElaborationError::ExpectedTypeFoundType(*p_inner, annotated_type_v, v_type))
            }
        },
        Pattern::Binder(generic) => {
            ctx.insert_type(generic, v_type);
            env.insert(generic, v);
            Ok(())
        }
    }
}

// TODO: remove bind in favour of check_and_bind with holes
pub(crate) fn bind(_ctx: &mut Ctx, _env: &mut Env, _p: &Pattern, mut _v: Value) -> Result<(), ElaborationError> {
    // unify(ctx, env, &mut p.clone(), &mut v)?;
    // Ok(())

    todo!()
}

pub(crate) fn infer_pattern(ctx: &mut Ctx, env: &mut Env, p: Pattern) -> Result<Value, ElaborationError> {
    let (ty, has_holes) = infer_holed_pattern(ctx, env, p)?;
    if has_holes {
        panic!("oi! this pattern shouldnt' 'ave 'oles innit") // TODO: write error messages that aren't dumb/use ElaborationError
    }
    Ok(ty)
}

pub(crate) fn infer_holed_pattern(ctx: &mut Ctx, env: &mut Env, p: Pattern) -> Result<(Value, bool), ElaborationError> {
    match p {
        Pattern::Ignore | Pattern::Binder(_) => {
            let h = env.new_hole();
            Ok((h.into(), true))
        },
        Pattern::EmptyTuple => Ok((Value::Unit, false)),
        Pattern::Annotation(p_inner, type_term) => {
            let ty = evaluate(ctx, env, *type_term)?.value;
            check_holed_pattern(ctx, env, *p_inner, ty)
        },
    }
}

// Only ever used in `infer_holed_pattern`, so `ty` is assumed to be fully evaluated
fn check_holed_pattern(_ctx: &mut Ctx, _env: &mut Env, p: Pattern, _ty: Value) -> Result<(Value, bool), ElaborationError> {
    match p {
        Pattern::Ignore => todo!(),
        Pattern::Annotation(..) => todo!(),
        Pattern::EmptyTuple => todo!(),
        Pattern::Binder(..) => todo!()

        // (Value::Tuple(_, _), ty) => todo!(),

        // (Value::Annotation(p_inner, type_term), ty) => todo!(),

        // (Value::EmptyTuple, Value::Unit) | 
        // (Value::NatNum(_), Value::Nat) |
        // (Value::StrLiteral(_), Value::Str) |
        // (Value::BlankBinder | Value::Binder(_), _) => Ok(()),

        // (p @ (Value::EmptyTuple | Value::NatNum(_) | Value::StrLiteral(_)), ty) => todo!(), // TODO: Expected X, Found Y error but for incongruent annotations

        // (Value::Str |
        // Value::Nat |
        // Value::Unit |
        // Value::Neutral(_) |
        // Value::Hole(_) |
        // Value::Type |
        // Value::FuncType(..) |
        // Value::TupleType(..) |
        // Value::Func(..) |
        // Value::ExternalFunc(_), _) => unreachable!(),
    }
}
