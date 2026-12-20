From Stdlib Require Import List PeanoNat Bool.
Import ListNotations.

(* We omit the invalid keyword case since we can safely assume it has been checked properly in the lexer. *)
Inductive stack_keyword : Type :=
    | KPop
    | KDup
    | KSwap
    | KPopAll
    | KOver
    | KRot
    | KRRot
    | KNip
    | KTuck
    | KRev
    | KDepth.

Scheme Equality for stack_keyword.

Definition sym := nat.

Inductive insertable : Type :=
    | IKw (k : stack_keyword)
    | IFresh.

Scheme Equality for insertable.

(* We omit parameters and return values, assuming they have been checked in the stack block parser. *)
Inductive expr_class : Type :=
    | EConst (key : nat)
    | EEffect (pops pushes : nat).

Scheme Equality for expr_class.

Inductive stack_block_expr : Type :=
    | SBKw (k : stack_keyword)
    | SBExpr (e : expr_class).

Scheme Equality for stack_block_expr.

Definition body := list stack_block_expr.

Definition is_expr (b: stack_block_expr) : bool :=
  match b with SBExpr _ => true | SBKw _ => false end. 

Inductive correction : Type :=
    | Insert (before : nat) (with_ : insertable)
    | Replace (pos: nat) (with_ : insertable).

Scheme Equality for correction.

Record instance : Type := {
    pre : list sym;
    post : list sym;
    prog : body;
}.
      
