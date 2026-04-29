use super::*;

pub fn check(ctx: &mut Ctx, env: &mut Env, t: Term, mut ty: Value) -> Result<Term, ElaborationError> {
    env.update_hole(&mut ty)?;
    if let Value::Hole(_) = ty {
        let (t, mut t_type) = infer(ctx, env, t)?;
        unify(ctx, env, &mut t_type, &mut ty)?;
        return Ok(t)
    }
    match t {
        Term::Generic(x) => {
            match env.get_binding(x).and_then(|g| env.get_substitution(g)) {
                Some(v) => {
                    let q = quote(ctx, env, v)?;
                    check(ctx, env, q, ty)
                },
                None => {
                    ctx.insert_type(x, ty);
                    Ok(Term::Generic(x))
                }
            }
        },
        // Term::Hole(..) => todo!(),
        Term::Let(..) => todo!(),
        Term::Func(func) => {
            let Value::FuncType(func_type) = ty else {
                todo!() // TODO: Improve error
            };

            Ok(Term::Func(check_func(ctx, env, func, func_type)?))
        },
        Term::Tuple(tuple) => {
            let Value::TupleType(tuple_type) = ty else {
                todo!() // TODO: improve error
            };

            Ok(Term::Tuple(check_tuple(ctx, env, tuple, tuple_type)?))
        },
        Term::Hole(..) |
        Term::Nat |
        Term::Str |
        Term::Unit |
        Term::Type |
        Term::NatNum(..) |
        Term::StrLiteral(..) |
        Term::Call(..) |
        Term::EmptyTuple |
        Term::FuncType(..) |
        Term::ExternalFunc(..) |
        Term::TupleType(..) => {
            let (t_prime, mut ty_prime) = infer(ctx, env, t)?;
            if equal(ctx, env, &mut ty, &mut ty_prime) {
                Ok(t_prime)
            }
            else {
                unimplemented!() // TODO: generate appropriate error message
            }
        },
        Term::Annotation(annotation_t) => todo!(),
        Term::First(first) => todo!(),
        Term::Second(second) => todo!(),
    }
}

pub fn check_func(ctx: &mut Ctx, env: &mut Env, func: Func<(), Term>, mut func_type: FuncType<Env, Value, Term>) -> Result<Func<(), Term>, ElaborationError> {
    let g = GenericV::new();

    func_type.env.start_scope();
    
    check_and_bind(ctx, env, func_type.pattern, g.into(), *func_type.arg_type.clone())?;
    let body_type_eval = evaluate(ctx, &mut func_type.env, *func_type.body_type)?;

    func_type.env.end_scope();

    env.start_scope();

    check_and_bind(ctx, env, func.pattern.clone(), g.into(), *func_type.arg_type)?;
    let body = check(ctx, env, *func.body, body_type_eval.value)?;

    env.end_scope();

    Ok(Func { env: (), pattern: func.pattern, body: Box::new(body) })
}

// TODO: test me    
pub fn check_tuple(ctx: &mut Ctx, env: &mut Env, tuple: Tuple<Term, Term>, tuple_type: TupleType<Value, Term>) -> Result<Tuple<Term, Term>, ElaborationError> { 
    let g = GenericV::new();

    let l = Box::new(check(ctx, env, *tuple.0, *tuple_type.left_type.clone())?);

    env.start_scope();

    check_and_bind(ctx, env, tuple_type.pattern, g.into(), *tuple_type.left_type)?;
    let r_type_eval = evaluate(ctx, env, *tuple_type.right_type)?;

    let r = Box::new(check(ctx, env, *tuple.1, r_type_eval.value)?);

    env.end_scope();

    Ok(Tuple(l, r))
}

pub fn infer(ctx: &mut Ctx, env: &mut Env, t: Term) -> Result<(Term, Value), ElaborationError> {
    dbg!("aaa");
    match t {
        Term::Generic(x) => infer_generic(ctx, env, x),
        Term::Hole(_h) => todo!(),
        Term::Let(term) => infer_let(ctx, env, term),
        
        Term::Func(term) => infer_func(ctx, env, term)
            .map(|(f, f_type)| (Term::Func(f), Value::FuncType(f_type))),
        Term::Call(call) => infer_call(ctx, env, call)
            .map(|(f, f_type)| (Term::Call(f), f_type)),
        Term::FuncType(f_type) => infer_func_type(ctx, env, f_type)
            .map(|term| (Term::FuncType(term), Value::Type)),

        Term::ExternalFunc(f) => infer_external_func(ctx, env, f)
            .map(|(f, f_type)| (Term::ExternalFunc(f), Value::FuncType(f_type))),

        Term::Tuple(tup) => infer_tuple(ctx, env, tup)
            .map(|(t, t_type)| (Term::Tuple(t), Value::TupleType(t_type))),
        Term::TupleType(t_type) => infer_tuple_type(ctx, env, t_type)
            .map(|term| (Term::TupleType(term), Value::Type)),

        Term::NatNum(n) => Ok((Term::NatNum(n), Value::Nat)),
        Term::StrLiteral(s) => Ok((Term::StrLiteral(s), Value::Str)),
        Term::EmptyTuple => Ok((Term::EmptyTuple, Value::Unit)),
        ty @ (
            Term::Unit |
            Term::Nat |
            Term::Str |
            Term::Type
        ) => Ok((ty, Value::Type)),
        Term::Annotation(_annotation_t) => todo!(),
        Term::First(_first) => todo!(),
        Term::Second(_second) => todo!(),
    } 
}

pub fn infer_generic(ctx: &mut Ctx, env: &mut Env, x: GenericT) -> Result<(Term, Value), ElaborationError> {
    match env.get_binding(x).and_then(|g| env.get_substitution(g)) {
        Some(v) => {
            let q = quote(ctx, env, v)?;
            infer(ctx, env, q)
        },
        None => Ok((Term::Generic(x), ctx.try_get_type(x)?))
    }
}

pub fn infer_let(ctx: &mut Ctx, env: &mut Env, term: Let<Term, Term>) -> Result<(Term, Value), ElaborationError> {
    let (patt_type, _) = infer_holed_pattern(ctx, env, term.pattern)?;
    check(ctx, env, *term.item, patt_type)?;
    infer(ctx, env, *term.rest)
}

pub fn infer_func(ctx: &mut Ctx, env: &mut Env, f: Func<(), Term>) -> Result<(Func<(), Term>, FuncType<Env, Value, Term>), ElaborationError> {
    env.start_scope();

    // TODO: add custom error message if pattern can't be inferred
    let arg_type = infer_pattern(ctx, env, f.pattern.clone())?;

    let g = GenericV::new().into();

    check_and_bind(ctx, env, f.pattern.clone(), g, arg_type.clone())?;

    let (body, body_type) = infer(ctx, env, *f.body)?;

    let body_type = quote(ctx, env, body_type)?;

    env.end_scope();

    let func = Func {
        env: (),
        pattern: f.pattern.clone(), 
        body: Box::new(body)
    };
    let func_type = FuncType {
        env: env.clone_for_closure(),
        pattern: f.pattern,
        arg_type: Box::new(arg_type),
        body_type: Box::new(body_type),
    };

    Ok((func, func_type))
}

pub fn infer_call(ctx: &mut Ctx, env: &mut Env, call: Call<Box<Term>, Term>) -> Result<(Call<Box<Term>, Term>, Value), ElaborationError> {
    env.start_scope(); // TODO: is this necessary?

    // TODO: remove this check
    let Term::Func(f) = *call.f else {
        todo!() // TODO: make error better
    };
    
    let (f, mut f_type) = infer_func(ctx, env, f)?;

    let x = check(ctx, env, *call.arg, *f_type.arg_type.clone())?;

    let v_eval = evaluate(ctx, env, x.clone())?;

    f_type.env.start_scope();

    let g = GenericV::new();
    f_type.env.insert_substitution(g, v_eval.value);
    

    check_and_bind(ctx, &mut f_type.env, f_type.pattern, g.into(), *f_type.arg_type)?;

    let ft_body_type = evaluate(ctx, &mut f_type.env, *f_type.body_type)?;

    f_type.env.end_scope();

    env.end_scope();

    Ok((
        Call { f: Box::new(f.into()), arg: Box::new(x) },
        ft_body_type.value
    ))
}

pub fn infer_func_type(ctx: &mut Ctx, env: &mut Env, f_type: FuncType<(), Term, Term>) -> Result<FuncType<(), Term, Term>, ElaborationError> {
    let g = GenericV::new();

    env.start_scope();
    ctx.start_scope();

    // TODO: simplify
    
    let arg_type = check(ctx, env, *f_type.arg_type, Value::Type)?;
    let arg_type_eval = evaluate(ctx, env, arg_type.clone())?;

    check_and_bind(ctx, env, f_type.pattern.clone(), g.into(), arg_type_eval.value)?;
    let body_type = check(ctx, env, *f_type.body_type, Value::Type)?;

    let pi = FuncType { env: (), pattern: f_type.pattern, arg_type: Box::new(arg_type), body_type: Box::new(body_type) };

    ctx.end_scope();
    env.end_scope();

    Ok(pi)
}

pub fn infer_external_func(_ctx: &mut Ctx, _env: &mut Env, _f: ExternalFunction) -> Result<(ExternalFunction, FuncType<Env, Value, Term>), ElaborationError> {
    todo!()
}

pub fn infer_call_external(_ctx: &mut Ctx, _env: &mut Env, _call: Call<ExternalFunction, Term>) -> Result<(Call<ExternalFunction, Term>, FuncType<Env, Value, Term>), ElaborationError> {
    todo!()
}

pub fn infer_tuple(ctx: &mut Ctx, env: &mut Env, tup: Tuple<Term, Term>) -> Result<(Tuple<Term, Term>, TupleType<Value, Term>), ElaborationError> {
    let (l, l_type) = infer(ctx, env, *tup.0)?;
    let (r, r_type) = infer(ctx, env, *tup.1)?;
    let r_type = quote(ctx, env, r_type)?;

    Ok((
        Tuple(Box::new(l), Box::new(r)),
        TupleType {
            pattern: Pattern::Ignore,
            left_type: Box::new(l_type),
            right_type: Box::new(r_type),
        }
    ))
}

pub fn infer_tuple_type(ctx: &mut Ctx, env: &mut Env, t_type: TupleType<Term, Term>) -> Result<TupleType<Term, Term>, ElaborationError> {
    let g = GenericV::new();

    let l_type = check(ctx, env, *t_type.left_type, Value::Type)?;
    let l_type_eval = evaluate(ctx, env, l_type.clone())?;
    
    env.start_scope();

    check_and_bind(ctx, env, t_type.pattern.clone(), g.into(), l_type_eval.value)?;
    let r_type = check(ctx, env, *t_type.right_type, Value::Type)?;
    let sigma = TupleType { 
        pattern: t_type.pattern,
        left_type: Box::new(l_type),
        right_type: Box::new(r_type)
    };

    env.end_scope();

    Ok(sigma)
}

#[cfg(test)]
pub mod tests {
    use super::{*, super::tests::*};

    pub fn surface_check(s: SurfaceTerm, ty: SurfaceTerm) -> Result<Term, ElaborationError> {
        let mut ctx = Ctx::empty();
        surface_check_with_context(&mut ctx, s, ty)
    }

    pub fn surface_check_with_context(ctx: &mut Ctx, s: SurfaceTerm, ty: SurfaceTerm) -> Result<Term, ElaborationError> {
        let env = &mut ctx.global_environment();

        let term_ty = to_core(ctx, ty).unwrap();
        let term = to_core(ctx, s).unwrap();

        let term_ty = evaluate(ctx, env, term_ty).unwrap();
        println!("Checking starts here.");
        check(ctx, env, term, term_ty.value)
    }

    pub fn surface_infer_with_context(ctx: &mut Ctx, s: SurfaceTerm) -> Result<(Term, Value), ElaborationError> {
        let env = &mut ctx.global_environment();

        let term = to_core(ctx, s).unwrap();
        println!("Inferrence starts here.");
        infer(ctx, env, term)
    }

    #[test]
    fn check_empty_tuple() {
        surface_check(EMPTY_TUPLE, UNIT).unwrap();
    }

    #[test]
    fn check_unit() {
        surface_check(UNIT, TYPE).unwrap();
    }

    #[test]
    fn check_type() {
        surface_check(TYPE, TYPE).unwrap();
    }

    #[test]
    fn check_func_1() {
        surface_check(
            func(pattern::var("x"), var("x")), 
            func_type(pattern::var("x"), UNIT, UNIT)
        ).unwrap();
    }

    #[test]
    fn infer_func_1() {
        let ctx = &mut Ctx::empty();
        let env = &mut ctx.global_environment();

        let (_, mut ty) = surface_infer_with_context(ctx, func(pattern::annot(pattern::var("x"), UNIT), var("x"))).unwrap();

        let mut ty_prime = surface_evaluate_with_context(ctx, func_type(pattern::var("x"), UNIT, UNIT)).unwrap();

        assert!(equal(ctx, env, &mut ty, &mut ty_prime));
    }

    #[test]
    fn infer_empty_tuple() {
        let ctx = &mut Ctx::empty();
        let env = &mut ctx.global_environment();

        let (_, mut ty) = surface_infer_with_context(ctx, EMPTY_TUPLE).unwrap();

        assert!(equal(ctx, env, &mut ty, &mut Value::Unit))
    }

    #[test]
    fn infer_tuple() {
        let ctx = &mut Ctx::empty();
        let env = &mut ctx.global_environment();

        let (_, mut ty) = surface_infer_with_context(ctx, tuple(EMPTY_TUPLE, nat(0u32))).unwrap();

        let ty2 = to_core(ctx, tuple_type(pattern::IGNORE, UNIT, NAT)).unwrap();
        let mut ty2 = evaluate(ctx, env, ty2).unwrap();

        assert!(equal(ctx, env, &mut ty, &mut ty2.value));
    }
}