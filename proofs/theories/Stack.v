From Stdlib Require Import List.
Import ListNotations.
From StackRepair Require Import Syntax.

Inductive val : Type :=
  | VPre   (id : nat)
  | VFresh (n : nat)
  | VConst (id : nat).

Scheme Equality for val.

Record state : Type := {
  stk : list val;      
  ctr : nat;          
}.

Definition fresh (s : state) : val * state :=
  (VFresh (S (ctr s)), {| stk := stk s; ctr := S (ctr s) |}).

Definition push (v : val) (s : state) : state :=
  {| stk := v :: stk s; ctr := ctr s |}.

Definition apply_keyword (k : stack_keyword) (s : state) : option state :=
  let mk l := Some {| stk := l; ctr := ctr s |} in
  match k, stk s with
  | KPop,    _ :: r         => mk r
  | KDup,    x :: r         => mk (x :: x :: r)
  | KSwap,   x :: y :: r    => mk (y :: x :: r)
  | KPopAll, _              => mk []
  | KOver,   x :: y :: r    => mk (y :: x :: y :: r)
  | KRot,    c :: b :: a :: r => mk (a :: c :: b :: r)
  | KRRot,   c :: b :: a :: r => mk (b :: a :: c :: r)
  | KNip,    x :: _ :: r    => mk (x :: r)
  | KTuck,   x :: y :: r    => mk (x :: y :: x :: r)
  | KRev,    l              => mk (rev l)
  | KDepth,  _              => Some (push (VFresh (S (ctr s))) {| stk := stk s; ctr := S (ctr s) |})
  | _, _                    => None
  end.

Compute apply_keyword KRot {| stk := [VPre 0; VPre 1; VPre 2]; ctr := 0 |}.
Compute apply_keyword KRRot {| stk := [VPre 0; VPre 1; VPre 2]; ctr := 0 |}.
Compute apply_keyword KSwap {| stk := [VPre 0; VPre 1; VPre 2]; ctr := 0 |}.
Compute apply_keyword KDepth {| stk := [VPre 0; VPre 1; VPre 2]; ctr := 0 |}.
