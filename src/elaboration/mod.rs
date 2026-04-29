
mod surface;
mod environment;
mod evaluation;
mod type_checking;
mod pattern_matching;
mod external_function;
mod unification;

use std::sync::atomic::AtomicU32;

use derive_more::From;
use num_bigint::BigUint;
pub use surface::*;
pub use evaluation::*;
pub use environment::*;
use thiserror::Error;
pub use type_checking::*;
pub(crate) use pattern_matching::*;
pub use unification::*;

use self::external_function::ExternalFunction;

// XXX: type-check before evaluation
// XXX: guarantee scopes are sanitary
// XXX: re-evaluate values properly 

#[derive(Clone, Debug)]
pub enum Pattern {
    Ignore,
    EmptyTuple,
    Binder(GenericT),
    Annotation(Box<Pattern>, Box<Term>)
}

// // TODO: use this
// #[derive(Clone, Debug, From)]
// pub enum UntypedTerm {
//     Generic(GenericT),

//     Let(Let<UntypedTerm, UntypedTerm>),
//     Annotation(AnnotationT),

//     Call(Call<Box<UntypedTerm>, UntypedTerm>),

//     First(First<Box<UntypedTerm>>),

//     Second(Second<Box<UntypedTerm>>),

//     Func(Func<(), UntypedTerm>),
//     ExternalFunc(ExternalFunction),

//     Tuple(Tuple<UntypedTerm, UntypedTerm>),

//     EmptyTuple,
//     NatNum(BigUint),
//     StrLiteral(String),

//     FuncType(FuncType<(), UntypedTerm, UntypedTerm>),
//     TupleType(TupleType<UntypedTerm, UntypedTerm>),
//     Unit,
//     Nat,
//     Str,
    
//     Type,
// }

// TODO: add annotations to AST
#[derive(Clone, Debug, From)]
pub enum Term {
    Let(Let<Term, Term>),
    Annotation(AnnotationT),

    Call(Call<Box<Term>, Term>),
    // Call(Call<Func<(), Term>, Term>),
    // CallExternal(Call<ExternalFunction, Box<Term>>),
    // CallGeneric(Call<GenericT, Term>),
    // CallHole(Call<Hole, Term>),

    First(First<Box<Term>>),
    // FirstGeneric(First<GenericT>),
    // FirstHole(First<Hole>),

    Second(Second<Box<Term>>),
    // SecondGeneric(Second<GenericT>),
    // SecondHole(Second<Hole>),

    Func(Func<(), Term>),
    ExternalFunc(ExternalFunction),

    Tuple(Tuple<Term, Term>),

    EmptyTuple,
    NatNum(BigUint),
    StrLiteral(String),

    FuncType(FuncType<(), Term, Term>),
    TupleType(TupleType<Term, Term>),
    Unit,
    Nat,
    Str,
    
    Type,

    Generic(GenericT),
    Hole(Hole),
}

#[derive(Clone, Debug, From)]
pub enum Value {
    // Concrete
    Type,

    FuncType(FuncType<Env, Value, Term>),
    TupleType(TupleType<Value, Term>),
    Unit,
    Nat,
    Str,

    Func(Func<Env, Term>), 
    ExternalFunc(ExternalFunction),
    Tuple(Tuple<Value, Value>),
    EmptyTuple, 
    NatNum(BigUint),
    StrLiteral(String),

    Generic(GenericV),
    Call(Call<Box<Value>, Value>),

    // Hole
    Hole(Hole),
}

// #[derive(Clone, Debug, From)]
// pub enum ConcreteValue {
//     Type,

//     FuncType(FuncType<Env, ConcreteValue, Term>),
//     TupleType(TupleType<ConcreteValue, Term>),
//     Unit,
//     Nat,
//     Str,

//     // TODO: why is hole a concrete value?
//     Hole(Hole),

//     Func(Func<Env, Term>), 
//     ExternalFunc(ExternalFunction),
//     Tuple(Tuple<ConcreteValue, ConcreteValue>),
//     EmptyTuple, 
//     NatNum(BigUint),
//     StrLiteral(String),
// }

// #[derive(Clone, Debug, From)]
// pub enum NeutralValue {
//     NeutralGeneric(GenericV),
//     NeutralCall(Call<Box<NeutralValue>, Value>),
//     NeutralLet(Pattern, Box<NeutralValue>, Box<Term>),
//     NeutralExternalCall(Box<ExternalFunction>, Box<NeutralValue>),
//     NeutralTuple1(Tuple<Box<NeutralValue>, Box<Value>>),
//     NeutralTuple2(Box<ConcreteValue>, Box<NeutralValue>),
//     NeutralTupleType(TupleType<NeutralValue, Term>)
// }

// #[derive(Clone, Debug, From)]
// pub enum CategorizedValue {
//     Concrete(ConcreteValue),
//     Neutral(NeutralValue),
//     Hole(Hole),
// }

#[derive(Clone, Copy, Debug, Hash, Eq, PartialEq)]
pub struct GenericT(u32);

#[derive(Clone, Copy, Debug, Hash, Eq, PartialEq, Ord, PartialOrd)]
pub struct Hole(u32);

#[derive(Clone, Debug)]
pub struct AnnotationT {
    term: Box<Term>,
    t_type: Box<Term>,
}

#[derive(Clone, Debug)]
pub struct Let<Item, Rest> {
    pub pattern: Pattern,
    pub item: Box<Item>,
    pub rest: Box<Rest>
}

#[derive(Clone, Debug)]
pub struct Func<E, Body> {
    env: E,
    pattern: Pattern,
    body: Box<Body>
}

#[derive(Clone, Debug)]
pub struct Call<F, Arg> {
    f: F, 
    arg: Box<Arg>
}

#[derive(Clone, Debug)]
pub struct Tuple<T, U>(Box<T>, Box<U>);

#[derive(Clone, Debug)]
pub struct First<T>(T);

#[derive(Clone, Debug)]
pub struct Second<T>(T);

#[derive(Clone, Debug)]
pub struct FuncType<E, Arg, Body> {
    pub env: E,
    pub pattern: Pattern,
    pub arg_type: Box<Arg>,
    pub body_type: Box<Body>
}

#[derive(Clone, Debug)]
pub struct TupleType<Left, Right> {
    pub pattern: Pattern,
    pub left_type: Box<Left>,
    pub right_type: Box<Right>
}

#[derive(Clone, Copy, Debug, Eq, PartialEq, Hash)]
pub struct GenericV(u32);

#[derive(Clone, Debug)]
pub struct TupleTypeV {
    pattern: Pattern,
    left_type: Box<Value>,
    right_type: Box<Term>
}

#[derive(Clone, Debug, Error)]
pub enum ElaborationError {
    #[error("Identifier {0} not found")]
    IdentifierNotFound(String),
    #[error("Binding {0:?} not found")]
    BindingNotFound(GenericT),
    #[error("Unbinding {0:?} not found")]
    UnbindingNotFound(GenericV),
    #[error("Hole {0:?} not found")]
    HoleNotFound(Hole),
    #[error("Type {0:?} not found")]
    TypeNotFound(GenericT),
    #[error("Invalid call")]
    InvalidCall(Value),
    #[error("Can't find type of {0:?}")]
    CannotFindTypeOf(GenericT),
    #[error("Error binding to {0:?}: expected type {1:?}, found {2:?}")]
    ExpectedTypeFoundType(Pattern, Value, Value),
    #[error("{0}")]
    UnificationError(UnificationError)
}

impl From<UnificationError> for ElaborationError {
    fn from(value: UnificationError) -> Self {
        match value {
            UnificationError::ElaborationError(e) => *e,
            value @ UnificationError::ExpectedThisGotThat(..) => ElaborationError::UnificationError(value)
        }
    }
}

static NEW_GENERIC_T: AtomicU32 = AtomicU32::new(0);

impl GenericT {
    pub fn new() -> GenericT {
        let id = NEW_GENERIC_T.fetch_add(1, std::sync::atomic::Ordering::SeqCst);
        GenericT(id)
    }
}

static NEW_GENERIC_V: AtomicU32 = AtomicU32::new(0);

impl GenericV {
    pub fn new() -> GenericV {
        let id = NEW_GENERIC_V.fetch_add(1, std::sync::atomic::Ordering::SeqCst);
        GenericV(id)
    }
}

static NEW_HOLE: AtomicU32 = AtomicU32::new(0);

impl Hole {
    pub fn new() -> Hole {
        let id = NEW_HOLE.fetch_add(1, std::sync::atomic::Ordering::SeqCst);
        Hole(id)
    }
}

#[cfg(test)]
pub mod tests {
    use super::*;

    use crate::elaboration::{Term, Ctx};

    use super::{to_core, IdentifierError, SurfacePattern, SurfaceTerm};

    pub const UNIT: SurfaceTerm = SurfaceTerm::Unit;
    pub const TYPE: SurfaceTerm = SurfaceTerm::Type;
    pub const EMPTY_TUPLE: SurfaceTerm = SurfaceTerm::EmptyTuple;
    pub const NAT: SurfaceTerm = SurfaceTerm::Nat;

    pub mod pattern {
        use super::*;

        pub const IGNORE: SurfacePattern = SurfacePattern::Ignore;

        pub fn var(id: impl Into<String>) -> SurfacePattern {
            SurfacePattern::Generic(id.into())
        }

        pub fn annot(p: SurfacePattern, ty: SurfaceTerm) -> SurfacePattern {
            SurfacePattern::Annotation(Box::new(p), Box::new(ty))
        }
    }

    pub fn var(id: impl Into<String>) -> SurfaceTerm {
        SurfaceTerm::Generic(id.into())
    }

    pub fn nat(n: impl Into<BigUint>) -> SurfaceTerm {
        SurfaceTerm::NatNum(n.into())
    }

    pub fn func(arg: SurfacePattern, body: SurfaceTerm) -> SurfaceTerm {
        SurfaceTerm::Func(arg, Box::new(body))
    }

    pub fn func_type(p: SurfacePattern, arg_type: SurfaceTerm, arg_body: SurfaceTerm) -> SurfaceTerm {
        SurfaceTerm::FuncType(p, Box::new(arg_type), Box::new(arg_body))
    }

    pub fn tuple(l: SurfaceTerm, r: SurfaceTerm) -> SurfaceTerm {
        SurfaceTerm::BinaryTuple(Box::new(l), Box::new(r))
    }

    pub fn tuple_type(patt: SurfacePattern, l_type: SurfaceTerm, r_type: SurfaceTerm) -> SurfaceTerm {
        SurfaceTerm::BinaryTupleType(patt, Box::new(l_type), Box::new(r_type))
    }

    pub fn call(f: SurfaceTerm, x: SurfaceTerm) -> SurfaceTerm {
        SurfaceTerm::Call(Box::new(f), Box::new(x))
    }

    pub fn core(t: SurfaceTerm) -> Result<Term, IdentifierError> {
        let mut ctx = Ctx::empty();
        to_core(&mut ctx, t)
    }

    // TODO: determine if this is even correct
    pub fn term_eq(ctx: &mut Ctx, l: Term, r: Term) -> bool {
        let mut env = &mut ctx.global_environment();
        let l = evaluate(ctx, &mut env, l);
        let r = evaluate(ctx, &mut env, r);
        return equal(ctx, &mut env, &mut l.unwrap().value, &mut r.unwrap().value)
    }

    pub fn surface_evaluate(s: SurfaceTerm) -> Result<Value, ElaborationError> {
        let mut ctx = Ctx::empty();
        surface_evaluate_with_context(&mut ctx, s)
    }

    pub fn surface_evaluate_with_context(ctx: &mut Ctx, s: SurfaceTerm) -> Result<Value, ElaborationError> {
        let mut env = &mut ctx.global_environment();
        let term = to_core(ctx, s).unwrap();
        Ok(evaluate(ctx, &mut env, term)?.value)
    }
}

// TODO: uncomment/fix test cases
// #[cfg(test)]
// pub mod tests {
//     use super::*;

//     fn eval(t: Term) -> Result<Value, ElaborationError> {
//         let mut ctx = Context::default();
//         let mut env = Environment::default();
//         ctx.evaluate(&mut env, t)
//     }

//     fn func(arg: impl Into<String>, body: Term) -> Term {
//         Term::Func(Pattern::Id(arg.into()), Box::new(body))
//     }

//     fn call(f: Term, x: Term) -> Term {
//         Term::Call(Box::new(f), Box::new(x))
//     }

//     fn var(id: impl Into<String>) -> Term {
//         Term::Id(id.into())
//     }

//     #[test]
//     fn basic() {
//         println!("{:?}", eval(call(func("x", Term::EmptyTuple), Term::EmptyTuple)));
//     }

//     #[test]
//     fn basic_2() {
//         println!("{:?}", eval(call(func("x", var("x")), Term::EmptyTuple)));
//     }

//     #[test]
//     fn basic_3() {
//         println!("{:?}", eval(call(func("x", func("y", var("x"))), Term::EmptyTuple)));
//     }
// }