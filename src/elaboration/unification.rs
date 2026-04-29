use super::*; 
use thiserror::Error;

#[derive(Clone, Error, Debug)]
pub enum UnificationError {
    
    #[error("Expected {0:?}, got {1:?}")]
    ExpectedThisGotThat(Value, Value),

    #[error("{0}")]
    ElaborationError(Box<ElaborationError>),
}

impl From<ElaborationError> for UnificationError {
    fn from(value: ElaborationError) -> Self {
        match value {
            ElaborationError::UnificationError(u) => u,
            e => UnificationError::ElaborationError(e.into())
        }
    }
}

pub fn equal(ctx: &mut Ctx, env: &mut Env, l: &mut Value, r: &mut Value) -> bool {
    unify(ctx, env, l, r).is_ok()
}

// Returns true if the output has holes
pub fn unify(ctx: &mut Ctx, env: &mut Env, l: &mut Value, r: &mut Value) -> Result<bool, UnificationError> {
    match (l, r) {
        (Value::Generic(g1), Value::Generic(g2)) if g1 == g2 => Ok(true),
        (Value::Type, Value::Type) |
        (Value::Unit, Value::Unit) |
        (Value::Nat, Value::Nat) |
        (Value::Str, Value::Str) |
        (Value::EmptyTuple, Value::EmptyTuple) => Ok(false),

        (Value::ExternalFunc(f1), Value::ExternalFunc(f2))  if f1 == f2 => Ok(false),
        (Value::NatNum(n1), Value::NatNum(n2))              if n1 == n2 => Ok(false),
        (Value::StrLiteral(s1), Value::StrLiteral(s2))      if s1 == s2 => Ok(false),

        (Value::Func(f1), Value::Func(f2)) => {
            unify_func(ctx, env, f1, f2)
        },
        (Value::FuncType(pi1), Value::FuncType(pi2)) => {
            unify_func_type(ctx, env, pi1, pi2)
        },
        (Value::Tuple(tuple1), Value::Tuple(tuple2)) => {
            unify_tuple(ctx, env, tuple1, tuple2)
        },
        (Value::TupleType(ttype1), Value::TupleType(ttype2)) => {
            unify_tuple_type(ctx, env, ttype1, ttype2)
        },
        (Value::Call(_call1), Value::Call(_call2)) => {
            todo!()
        }
        // (Value::Neutral(n1), Value::Neutral(n2)) => {
        //     unify_neutral(ctx, env, n1, n2)
        // },
        
        (l @ Value::Hole(_), r @ Value::Hole(_)) => {
            unify_hole_hole(ctx, env, l, r)
        },
        (l @ Value::Hole(_), other) => {
            dbg!("c");
            unify_hole_other(ctx, env, l, other)
        },
        (other, r @ Value::Hole(_)) => {
            dbg!("d");
            unify_hole_other(ctx, env, r, other)
        },

        // (Value::Annotation(patt, _), other) => unify(ctx, env, &mut *patt.0, other),
        // (other, Value::Annotation(patt, _)) => unify(ctx, env, other, &mut *patt.0),

        (l, r @ (
            | Value::Generic(_)
            | Value::NatNum(_)
            | Value::StrLiteral(_)
            | Value::EmptyTuple
            | Value::Tuple(..)
            | Value::ExternalFunc(..)
            | Value::Func(..)
            | Value::Call(..)

            | Value::Nat
            | Value::Unit
            | Value::Str 
            | Value::TupleType(..)
            | Value::FuncType(..)
            | Value::Type 
        )) => Err(UnificationError::ExpectedThisGotThat(l.clone(), r.clone())),
    }
}

// (Value::Binder(..) | Value::BlankBinder | Value::Annotation(..), Value::Binder(..) | Value::BlankBinder | Value::Annotation(..)) => unimplemented!(),
// (Value::BlankBinder, _) | (_, Value::BlankBinder) => Ok(false),
// (Value::Binder(x), v) | (v, Value::Binder(x)) => {
//     env.insert(*x, v.clone());
//     Ok(false)
// },

fn unify_func(ctx: &mut Ctx, env: &mut Env, f1: &mut Func<Env, Term>, f2: &mut Func<Env, Term>) -> Result<bool, UnificationError> {
    let g = GenericV::new();

    f1.env.start_scope();
    bind(ctx, &mut f1.env, &f1.pattern, g.into())?;
    let mut val1 = evaluate_recoverable(ctx, &mut f1.env, (*f1.body).clone())?.value;
    f1.env.end_scope();

    f2.env.start_scope();
    bind(ctx, &mut f2.env, &f2.pattern, g.into())?;
    let mut val2 = evaluate_recoverable(ctx, &mut f1.env, (*f2.body).clone())?.value;
    f2.env.end_scope();
    
    env.start_scope();
    env.insert_binding(GenericT::new(), g); // FIXME: maybe unnecessary binding. will equality ever quote values?
    let res = unify(ctx, env, &mut val1, &mut val2)?;
    env.end_scope();

    Ok(res)
}

// TODO: is this even correct?
fn unify_func_type(
    ctx: &mut Ctx, 
    env: &mut Env, 
    pi1: &mut FuncType<Env, Value, Term>,
    pi2: &mut FuncType<Env, Value, Term>,
) -> Result<bool, UnificationError> {
    let g = GenericV::new();

    let arg_type_has_holes = unify(ctx, env, &mut pi1.arg_type, &mut pi2.arg_type)?;

    pi1.env.start_scope();
    bind(ctx, &mut pi1.env, &pi1.pattern, g.into())?;
    let mut val1 = evaluate_recoverable(ctx, &mut pi1.env, *pi1.body_type.clone())?.value;
    pi1.env.end_scope();

    pi2.env.start_scope();
    bind(ctx, &mut pi2.env, &pi2.pattern, g.into())?;
    let mut val2 = evaluate_recoverable(ctx, &mut pi2.env, *pi2.body_type.clone())?.value;
    pi2.env.end_scope();

    env.start_scope();
    env.insert_binding(GenericT::new(), g); // FIXME: maybe unnecessary binding. will equality ever quote values?
    let body_type_has_holes = unify(ctx, env, &mut val1, &mut val2)?;
    env.end_scope();

    Ok(arg_type_has_holes || body_type_has_holes)
}

fn unify_tuple(ctx: &mut Ctx, env: &mut Env, tuple1: &mut Tuple<Value, Value>, tuple2: &mut Tuple<Value, Value>) -> Result<bool, UnificationError> {
    let has_holes = unify(ctx, env, &mut tuple1.0, &mut tuple2.0)? || unify(ctx, env, &mut tuple1.1, &mut tuple2.1)?;
    Ok(has_holes)
}

fn unify_tuple_type(
    ctx: &mut Ctx, 
    env: &mut Env, 
    ttype1: &mut TupleType<Value, Term>,
    ttype2: &mut TupleType<Value, Term>
) -> Result<bool, UnificationError> {
    let has_holes = unify(ctx, env, &mut ttype1.left_type, &mut ttype2.left_type)?;

    let g = GenericV::new();

    env.start_scope();
    bind(ctx, env, &ttype1.pattern, g.into())?;
    let mut r1_type = evaluate(ctx, env, *ttype1.right_type.clone())?.value;
    env.end_scope();

    env.start_scope();
    bind(ctx, env, &ttype2.pattern, g.into())?;
    let mut r2_type = evaluate(ctx, env, *ttype1.right_type.clone())?.value;
    env.end_scope();

    env.start_scope();
    env.insert_binding(GenericT::new(), g); // FIXME: maybe unnecessary binding. will equality ever quote values?
    let has_holes = unify(ctx, env, &mut r1_type, &mut r2_type)? || has_holes;
    env.end_scope();

    Ok(has_holes)
}

// fn unify_neutral(ctx: &mut Ctx, env: &mut Env, n1: &mut NeutralValue, n2: &mut NeutralValue) -> Result<bool, UnificationError> {
//     match (n1, n2) {
//         (NeutralValue::Generic(g1), NeutralValue::Generic(g2)) if g1 == g2 => Ok(true),
//         (NeutralValue::Call(n1, v1), NeutralValue::Call(n2, v2)) => {
//             Ok(unify_neutral(ctx, env, n1, n2)? || unify(ctx, env, v1, v2)?)
//         },
//         (NeutralValue::ExternalCall(ext_fn1, n1), NeutralValue::ExternalCall(ext_fn2, n2)) => {
//             Ok(ext_fn1 == ext_fn2 || unify_neutral(ctx, env, n1, n2)?)
//         },
//         (NeutralValue::Tuple1(l1, r1), NeutralValue::Tuple1(l2, r2)) => {
//             Ok(unify_neutral(ctx, env, l1, l2)? || unify(ctx, env, r1, r2)?)
//         },
//         (NeutralValue::Tuple2(l1, r1), NeutralValue::Tuple2(l2, r2)) => {
//             Ok(unify(ctx, env, l1, l2)? || unify_neutral(ctx, env, r1, r2)?)
//         },

//         (NeutralValue::Let(patt, _, rest), other) => { 
//             env.start_scope();
//             bind(ctx, env, &patt, GenericV::new().into())?;
//             let mut rest = evaluate(ctx, env, *rest.clone())?;
//             let unity = unify(ctx, env, &mut rest, &mut other.clone().into());
//             env.end_scope();
//             unity
//         }
//         (other, NeutralValue::Let(patt, _, rest)) => {
//             env.start_scope();
//             bind(ctx, env, &patt, GenericV::new().into())?;
//             let mut rest = evaluate(ctx, env, *rest.clone())?;
//             let unity = unify(ctx, env, &mut other.clone().into(), &mut rest);
//             env.end_scope();
//             unity
//         },
//         (a, b @ (
//             NeutralValue::Tuple1(..) |
//             NeutralValue::Tuple2(..) |
//             NeutralValue::ExternalCall(..) |
//             NeutralValue::Generic(_) |
//             NeutralValue::Call(..)
//         )) => Err(UnificationError::ExpectedThisGotThat(a.clone().into(), b.clone().into())),
//     }
// }

fn unify_hole_hole(ctx: &mut Ctx, env: &mut Env, l: &mut Value, r: &mut Value) -> Result<bool, UnificationError> {
    env.update_hole(l)?;
    env.update_hole(r)?;

    match (l, r) {
        (Value::Hole(h1), Value::Hole(h2)) => {
            env.unify_empty_holes(*h1, *h2)?;
            Ok(true)
        },
        (l, r) => unify(ctx, env, l, r)
    }
}

fn unify_hole_other(ctx: &mut Ctx, env: &mut Env, l: &mut Value, other: &mut Value) -> Result<bool, UnificationError> {
    env.update_hole(l)?;
    if let Value::Hole(hole) = l {
        env.assign_to_empty_hole(*hole, other.clone())?;
        *l = other.clone();
        Ok(false)
    }
    else {
        unify(ctx, env, l, other)
    }
}

#[cfg(test)]
mod tests {
    // use super::*;
    use super::{super::tests::*, super::evaluation::tests::*};

    #[test]
    fn nat_unify() {
        assert_evaluates_to_eq(
            nat(3u32), 
            nat(3u32), 
        )
    }

    #[test]
    #[should_panic]
    fn nat_unify_err() {
        assert_evaluates_to_eq(
            nat(0u32), 
            nat(1u32), 
        )
    }
}