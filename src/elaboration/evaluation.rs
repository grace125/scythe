use super::*;

pub fn evaluate_recoverable(ctx: &mut Ctx, env: &mut Env, term: Term) -> Result<Evaluation<Value>, ElaborationError> {
    let depth = env.depth();
    env.start_scope();
    let eval = evaluate(ctx, env, term);
    env.end_scope_to_depth(depth);
    eval
}

pub struct Evaluation<T> {
    pub value: T,
    pub is_neutral: bool
}

impl<U> Evaluation<U> {
    fn into<V: From<U>>(self) -> Evaluation<V> {
        Evaluation { 
            value: self.value.into(), 
            is_neutral: self.is_neutral 
        }
    }
}

pub fn evaluate(ctx: &mut Ctx, env: &mut Env, term: Term) -> Result<Evaluation<Value>, ElaborationError> {
    match term {
        Term::Generic(term) => evaluate_generic(ctx, env, term),
        Term::Hole(h) => evaluate_hole(ctx, env, h),
        Term::Let(term) => {
            
            evaluate_let(ctx, env, term)
        },
        Term::Func(term) => Ok(evaluate_func(ctx, env, term)?.into()),
        Term::ExternalFunc(ext_func) => Ok(evaluate_external_func(ctx, env, ext_func)?.into()),
        Term::FuncType(term) => Ok(evaluate_func_type(ctx, env, term)?.into()),
        Term::Call(call) => evaluate_call(ctx, env, call),
        // Term::CallGeneric(call) => {
        //     // let arg_val = evaluate(ctx, env, *call.1)?;
        //     // Ok((NeutralValue::Call(Call(Box::new(NeutralValue::Generic(call.0)), arg_val)).into()))
        //     // TODO: (modern) why isn't this working?
        //     todo!()
        // },
        // Term::CallHole(..) => {
        //     todo!()
        // },
        Term::Annotation(_) => todo!(),
        // Term::CallExternal(call) => todo!(),
        Term::First(_) => todo!(),
        // Term::FirstGeneric(hole) => todo!(),
        Term::Second(_) => todo!(),
        // Term::SecondGeneric(hole) => todo!(),
        // TODO: make CallExternal return a neutral value?
        // Term::CallExternal(mut f, arg) => {
        //     let arg_val = evaluate(ctx, env, *arg)?;
        //     (f.func)(arg_val)
        // },
        Term::Tuple(tuple) => Ok(evaluate_tuple(ctx, env, tuple)?.into()),
        Term::TupleType(term) => Ok(evaluate_tuple_type(ctx, env, term)?.into()),
        Term::NatNum(n) => Ok(Evaluation { value: Value::NatNum(n), is_neutral: false }),
        Term::StrLiteral(s) => Ok(Evaluation { value: Value::StrLiteral(s), is_neutral: false }),
        Term::EmptyTuple => Ok(Evaluation { value: Value::EmptyTuple, is_neutral: false }),
        Term::Unit => Ok(Evaluation { value: Value::Unit, is_neutral: false }),
        Term::Nat => Ok(Evaluation { value: Value::Nat, is_neutral: false }),
        Term::Str => Ok(Evaluation { value: Value::Str, is_neutral: false }),
        Term::Type => Ok(Evaluation { value: Value::Type, is_neutral: false }),

    }
}

fn evaluate_generic(_ctx: &mut Ctx, _env: &mut Env, _g: GenericT) -> Result<Evaluation<Value>, ElaborationError> {
    todo!()
}

fn evaluate_hole(_ctx: &mut Ctx, _env: &mut Env, _h: Hole) -> Result<Evaluation<Value>, ElaborationError> {
    todo!()
}

fn evaluate_func(ctx: &mut Ctx, env: &mut Env, f: Func<(), Term>) -> Result<Evaluation<Func<Env, Term>>, ElaborationError> {
    let g = GenericV::new();
    env.start_scope();
    
    bind(ctx, env, &f.pattern, g.into())?;
    let body_eval = evaluate(ctx, env, *f.body)?;
    let body = Box::new(quote(ctx, env, body_eval.value)?);

    env.end_scope();

    Ok(Evaluation {
        value: Func { env: env.clone_for_closure(), pattern: f.pattern, body },
        is_neutral: body_eval.is_neutral
    })
}

fn evaluate_external_func(_ctx: &mut Ctx, _env: &mut Env, _f: ExternalFunction) -> Result<Evaluation<ExternalFunction>, ElaborationError> {
    todo!()
}

fn evaluate_func_type(ctx: &mut Ctx, env: &mut Env, f_type: FuncType<(), Term, Term>) -> Result<Evaluation<FuncType<Env, Value, Term>>, ElaborationError> {
    let arg_type = evaluate(ctx, env, *f_type.arg_type)?;
    let g = GenericV::new();

    env.start_scope();
    
    bind(ctx, env, &f_type.pattern, g.into())?;
    let body_type_eval = evaluate(ctx, env, *f_type.body_type)?;
    let body_type = Box::new(quote(ctx, env, body_type_eval.value)?);

    env.end_scope();

    Ok(Evaluation { 
        value: FuncType { 
            env: env.clone_for_closure(), 
            pattern: f_type.pattern, 
            arg_type: Box::new(arg_type.value), 
            body_type
        }, 
        is_neutral: arg_type.is_neutral || body_type_eval.is_neutral || todo!()
    })
}

fn evaluate_tuple_type(ctx: &mut Ctx, env: &mut Env, ttype: TupleType<Term, Term>) -> Result<Evaluation<TupleType<Value, Term>>, ElaborationError> {
    let left_type = evaluate(ctx, env, *ttype.left_type)?;
    let g = GenericV::new();

    env.start_scope();

    bind(ctx, env, &ttype.pattern, g.into())?;
    let right_type_eval = evaluate(ctx, env, *ttype.right_type)?;
    let right_type = Box::new(quote(ctx, env, right_type_eval.value)?);

    env.end_scope();

    Ok(Evaluation {
        value: TupleType { pattern: ttype.pattern, left_type: Box::new(left_type.value), right_type: right_type},
        is_neutral: left_type.is_neutral || right_type_eval.is_neutral || todo!()
    })
}

// evaluate_neutral_value(ctx, env, Value::Generic(env.try_get_binding(term)?))

// #[inline]
// fn evaluate_neutral_value(ctx: &mut Ctx, env: &mut Env, neutral: NeutralValue) -> Result<Value, ElaborationError> {
//     match neutral {
//         NeutralValue::Generic(g) => match env.get_substitution(g) {
//             Some(v) => if let Value::Neutral(n) = v {
//                 evaluate_neutral_value(ctx, env, n)
//             } else {
//                 Ok(v)
//             }
//             None => Ok(neutral.into()),
//         },
//         NeutralValue::Let(patt, bindee, rest) => {
//             let bindee = evaluate_neutral_value(ctx, env, *bindee)?;
//             evaluate_let(ctx, env, patt, bindee, *rest)
//         }
//         NeutralValue::Call(f, v) => evaluate_call(ctx, env, (*f).into(), v),
//         NeutralValue::ExternalCall(mut ext_call, n) => match evaluate_neutral_value(ctx, env, *n)? {
//             Value::Neutral(n) => Ok(Value::Neutral(NeutralValue::ExternalCall(ext_call, Box::new(n)))),
//             v => Ok((*ext_call.func)(v)?)
//         },
//         NeutralValue::Tuple1(l, r) => {
//             let l = evaluate_neutral_value(ctx, env, *l)?;
//             let r = if let Value::Neutral(n) = *r { evaluate_neutral_value(ctx, env, n)? } else { *r };
//             Ok(evaluate_tuple(ctx, env, l, r))
//         },
//         NeutralValue::Tuple2(l, r) => {
//             let r = evaluate_neutral_value(ctx, env, *r)?;
//             Ok(evaluate_tuple(ctx, env, *l, r))
//         },
//     }
// }

#[inline]
fn evaluate_call(_ctx: &mut Ctx, _env: &mut Env, _call: Call<Box<Term>, Term>) -> Result<Evaluation<Value>, ElaborationError> {
    // let f = evaluate_func(ctx, env, call.f)?;
    // let v = evaluate(ctx, env, *call.arg)?;

    // match f {
    //     Value::Neutral(n) => Ok(NeutralValue::Call(Box::new(n), v).into()),
    //     Value::Func(mut func_env, arg, body) => {
    //         func_env.start_scope();

    //         bind(ctx, &mut func_env, &arg, *v)?;
    //         let y = evaluate(ctx, &mut func_env, *body)?;

    //         func_env.end_scope();

    //         Ok(y)
    //     },
    //     Value::ExternalFunc(mut ext_func) => {
    //         if let Value::Neutral(n) = *v {
    //             Ok(Value::Neutral(NeutralValue::ExternalCall(Box::new(ext_func), Box::new(n))))
    //         }
    //         else {
    //             Ok((*ext_func.func)(*v)?)
    //         }
    //     }
    //     // INVARIANT: type-checking will guarantee that this case never happens
    //     _ => unreachable!()
    // }

    todo!()
}

// TODO: make evaluation something that can return whether a value is neutral
fn evaluate_external_call(_ctx: &mut Ctx, _env: &mut Env, _call: Call<ExternalFunction, Term>) -> Result<Evaluation<Value>, ElaborationError> {
    // let arg = evaluate(ctx, env, *call.arg)?;
    // if arg.
    todo!()
}

fn evaluate_tuple(ctx: &mut Ctx, env: &mut Env, tuple: Tuple<Term, Term>) -> Result<Evaluation<Tuple<Value, Value>>, ElaborationError> {
    let left = evaluate(ctx, env, *tuple.0)?;
    let right = evaluate(ctx, env, *tuple.1)?;
    Ok(Evaluation {
        value: Tuple(Box::new(left.value), Box::new(right.value)),
        is_neutral: left.is_neutral || right.is_neutral
    })
}


fn evaluate_let(_ctx: &mut Ctx, _env: &mut Env, _term: Let<Term, Term>) -> Result<Evaluation<Value>, ElaborationError> {
//  let item = evaluate(ctx, env, *term.item)?; term.pattern, item, *term.rest


//     if let Value::Neutral(n) = bindee {
//         let g = GenericV::new();
//         env.start_scope();
//         bind(ctx, env, &patt, g.into())?;
//         let rest_eval = evaluate(ctx, env, rest)?;
//         let rest = quote(ctx, env, rest_eval)?;
//         env.end_scope();
//         Ok(Value::Neutral(NeutralValue::Let(patt, Box::new(n), Box::new(rest))))
//     }
//     else {
//         bind(ctx, env, &patt, bindee)?;
//         evaluate(ctx, env, rest)
//     }
    todo!()
}

// Value::Neutral(NeutralValue::Call(n, v)) => Ok(Term::Call(
//     Box::new(quote(ctx, env, (*n).into())?), 
//     Box::new(quote(ctx, env, *v)?)
// )),
// Value::Neutral(NeutralValue::Let(patt, bindee, rest)) => Ok(Term::Let(
//     patt, 
//     Box::new(quote(ctx, env, (*bindee).into())?), 
//     rest
// )),
// Value::Neutral(NeutralValue::ExternalCall(ext_call, n)) => Ok(Term::Call(
//     Box::new(quote(ctx, env, Value::ExternalFunc(*ext_call))?), 
//     Box::new(quote(ctx, env, (*n).into())?)
// )),
// Value::Neutral(NeutralValue::Tuple1(l, r)) => Ok(Term::Tuple(
//     Box::new(quote(ctx, env, Value::Neutral(*l))?), 
//     Box::new(quote(ctx, env, *r)?), 
// )),
// Value::Neutral(NeutralValue::Tuple2(l, r)) => Ok(Term::Tuple(
//     Box::new(quote(ctx, env, *l)?), 
//     Box::new(quote(ctx, env, Value::Neutral(*r))?), 
// )),

pub fn quote(ctx: &mut Ctx, env: &mut Env, value: Value) -> Result<Term, ElaborationError> { 
    match value {
        Value::Hole(h) => Ok(Term::Hole(h)),

        Value::Generic(g) => Ok(quote_generic(ctx, env, g)?.into()),
        Value::Func(f) => Ok(quote_func(ctx, env, f)?.into()), // TODO: fix function quoting's exponential behaviour
        Value::Tuple(tuple) => Ok(quote_tuple(ctx, env, tuple)?.into()),
        Value::FuncType(pi) => Ok(quote_func_type(ctx, env, pi)?.into()),
        Value::TupleType(ttype) => Ok(quote_tuple_type(ctx, env, ttype)?.into()),
        Value::Call(call) => Ok(quote_call(ctx, env, call)?.into()),

        Value::EmptyTuple => Ok(Term::EmptyTuple),
        Value::NatNum(n) => Ok(Term::NatNum(n)),
        Value::StrLiteral(s) => Ok(Term::StrLiteral(s)),
        Value::ExternalFunc(ext_func) => Ok(Term::ExternalFunc(ext_func)),
        Value::Unit => Ok(Term::Unit),
        Value::Nat => Ok(Term::Nat),
        Value::Str => Ok(Term::Str),
        Value::Type => Ok(Term::Type),
    }
}

fn quote_generic(_ctx: &mut Ctx, env: &mut Env, g: GenericV) -> Result<GenericT, ElaborationError> {
    env.try_get_unbinding(g).map(|x| x.into())
}

fn quote_tuple(ctx: &mut Ctx, env: &mut Env, tuple: Tuple<Value, Value>) -> Result<Tuple<Term, Term>, ElaborationError> {
    Ok(Tuple(
        Box::new(quote(ctx, env, *tuple.0)?), 
        Box::new(quote(ctx, env, *tuple.1)?)
    ))
}

fn quote_call(_ctx: &mut Ctx, _env: &mut Env, _call: Call<Box<Value>, Value>) -> Result<Let<Term, Term>, ElaborationError> {
    todo!()
}

// TODO: this is definitely absolutely wrong
fn quote_tuple_type(ctx: &mut Ctx, env: &mut Env, ttype: TupleType<Value, Term>) -> Result<TupleType<Term, Term>, ElaborationError> {
    Ok(TupleType { pattern: ttype.pattern, left_type: Box::new(quote(ctx, env, *ttype.left_type)?), right_type: ttype.right_type })
}

fn quote_func(ctx: &mut Ctx, env: &mut Env, mut f: Func<Env, Term>) -> Result<Func<(), Term>, ElaborationError> {
    f.env.start_scope();
    env.start_scope();

    let g = GenericV::new();

    bind(ctx, &mut f.env, &f.pattern, g.into())?;
    bind(ctx, env, &f.pattern, g.into())?;

    let body_eval = evaluate(ctx, &mut f.env, *f.body)?;
    let new_f = Func {
        env: (),
        pattern: f.pattern, 
        body: Box::new(quote(ctx, env, body_eval.value)?)
    };

    env.end_scope();
    f.env.end_scope();

    Ok(new_f)
}

fn quote_func_type(ctx: &mut Ctx, env: &mut Env, mut pi: FuncType<Env, Value, Term>) -> Result<FuncType<(), Term, Term>, ElaborationError> {
    let g = GenericV::new();

    pi.env.start_scope();
    env.start_scope();

    let quoted_type = Box::new(quote(ctx, env, *pi.arg_type)?);

    bind(ctx, &mut pi.env, &pi.pattern, g.into())?;
    bind(ctx, env, &pi.pattern, g.into())?;

    let body_type_eval = evaluate(ctx, &mut pi.env, *pi.body_type)?;
    let new_pi = FuncType {
        env: (),
        pattern: pi.pattern,
        arg_type: quoted_type,
        body_type: Box::new(quote(ctx, env, body_type_eval.value)?),
    };

    env.end_scope();
    pi.env.end_scope();

    Ok(new_pi)
}


#[cfg(test)]
pub mod tests {
    use super::{*, super::tests::*};

    pub fn assert_evaluates_to(s: SurfaceTerm, mut v: Value) {
        let ctx = &mut Ctx::empty();
        let env = &mut ctx.global_environment();
        let mut w = surface_evaluate_with_context(ctx, s).unwrap();
        assert!(equal(ctx, env, &mut v, &mut w));
    }

    pub fn assert_evaluates_to_eq(s1: SurfaceTerm, s2: SurfaceTerm) {
        let ctx = &mut Ctx::empty();
        let env = &mut ctx.global_environment();
        let t1 = to_core(ctx, s1).unwrap();
        let t2 = to_core(ctx, s2).unwrap();
        let mut v1 = evaluate(ctx, env, t1).unwrap();
        let mut v2 = evaluate(ctx, env, t2).unwrap();
        let eq = equal(ctx, env, &mut v1.value, &mut v2.value);
        println!("{:?}", eq);
        assert!(eq);
    }

    #[test]
    fn evaluate_empty_tuple() {
        assert_evaluates_to(SurfaceTerm::EmptyTuple, Value::EmptyTuple)
    }

    #[test]
    fn evaluate_unit() {
        assert_evaluates_to(SurfaceTerm::Generic("Unit".to_owned()), Value::Unit)
    }

    #[test]
    fn evaluate_type() {
        assert_evaluates_to(SurfaceTerm::Generic("Type".to_owned()), Value::Type)
    }

    #[test]
    fn evaluate_func() {
        assert_evaluates_to_eq(
            func(pattern::var("x"), func(pattern::var("x"), var("x"))), 
            func(pattern::var("y"), func(pattern::var("z"), var("z"))), 
        );
    }

    #[test]
    fn evaluate_func_type() {
        assert_evaluates_to_eq(
            func_type(
                pattern::var("x"), 
                UNIT, 
                UNIT
            ), 
            func_type(
                pattern::var("y"), 
                UNIT, 
                UNIT
            ), 
        );
    }

    #[test]
    fn evaluate_binary_func_type() {
        assert_evaluates_to_eq(
            func_type(pattern::var("x"), UNIT, func_type(pattern::var("y"), UNIT, UNIT)), 
            func_type(pattern::var("x"), UNIT, func_type(pattern::var("x"), UNIT, UNIT)), 
        )
    }

    #[test]
    fn evaluate_func_type_complex() {
        assert_evaluates_to_eq(
            func_type(
                pattern::var("x"), 
                call(func(pattern::var("x"), var("x")), TYPE), 
                var("x")
            ), 
            func_type(
                pattern::var("y"), 
                TYPE, 
                var("y")
            ), 
        );
    }

    #[test]
    fn evaluate_call() {
        assert_evaluates_to(
            call(func(pattern::var("x"), EMPTY_TUPLE), EMPTY_TUPLE), 
            Value::EmptyTuple
        );
    }
    
    #[test]
    fn evaluate_neutral_call() {
        assert_evaluates_to_eq(
            func(pattern::var("f1"), call(var("f1"), EMPTY_TUPLE)), 
            func(pattern::var("f2"), call(var("f2"), EMPTY_TUPLE)), 
        );
    }


    #[test]
    fn evaluate_tuple() {
        assert_evaluates_to_eq(
            tuple(EMPTY_TUPLE, call(func(pattern::var("x"), var("x")), nat(3u32))), 
            tuple(call(func(pattern::var("x"), EMPTY_TUPLE), EMPTY_TUPLE), nat(3u32))
        )
    }

    #[test]
    fn evaluate_tuple_type() {
        assert_evaluates_to_eq(
            tuple_type(pattern::IGNORE, UNIT, UNIT), 
            tuple_type(pattern::var("x"), UNIT, UNIT), 
        )
    }
}