(* Executable and negative checks of the public model. No model
   equivalence is assumed. *)
From Stdlib Require Import List String Arith Lia.
From NM Require Import AuditBase.
From NM Require Lexical.
From NM Require Import LegacyBodyJudgments.
From NM Require Import Audit.
Import AuditBase.Semantics.
Import ListNotations Input Elaboration.
Local Open Scope string_scope.
Local Open Scope list_scope.

Example one_is_one : literal_tree_of "1" = LOne.
Proof. reflexivity. Qed.
Example integer_zero_needs_no_arithmetic : literal_tree_of "000" = LZero.
Proof. reflexivity. Qed.
Example decimal_scale_is_ordered : literal_tree_of "1e-3" =
  LDiv (LFloat LOne)
    (LMul (LMul (LFloat (small_nat 10)) (LFloat (small_nat 10))) (LFloat (small_nat 10))).
Proof. reflexivity. Qed.
Example one_does_not_insert_a_multiply : forall W C code t,
  Literal W C (literal_tree_of "1") code t -> exists value, code = EVal value.
Proof. intros W C code t H. inversion H; subst. eauto. Qed.

Example bare_return_requires_unit : forall W P F C exp code t,
  fr_ret F = Some never -> ~ Ex W P F C (AEReturn None) exp code t.
Proof. intros W P F C exp code t Never Related. inversion Related; subst; unfold never in *; congruence. Qed.
Example receiver_slot_is_reserved : forall F receiver,
  Numbering F (Some receiver) [] -> slook "x" (fr_var F) <> Some 0.
Proof. intros F receiver [_ [_ [Reserved _]]]. exact (Reserved "x"). Qed.
Example generations_cannot_repeat : forall W F C g,
  ~ FreshFor W F C [g;g].
Proof. intros W F C g [Distinct _]. inversion Distinct; subst. apply H1. simpl; auto. Qed.

Example shadowing_is_resolved_before_typing :
  Lexical.block (fun _ => []) (Lexical.Scope [] [] [])
    (ABlock [ASLet "x" None AEUnit; ASVar "x" None (AEPath ["x"] None);
             ASAssign "x" AEUnit] (Some (AEPath ["x"] None))) (Lexical.State 0 []) =
  let x := Lexical.local_key 1 "x" in let y := Lexical.local_key 2 "x" in
  inl (ABlock [ASLet x None AEUnit; ASVar y None (AEPath [x] None);
               ASAssign y AEUnit] (Some (AEPath [y] None)), Lexical.State 3 []).
Proof. reflexivity. Qed.

Example repeated_parameters_keep_the_same_key :
  Lexical.declaration (fun _ => []) (Lexical.Scope [] [] [])
    (ADFn RPlain "f" [("x",ATUnit);("x",ATUnit)] None None) (Lexical.State 0 []) =
  let x := Lexical.local_key 0 "x" in
  inl (ADFn RPlain "f" [(x,ATUnit);(x,ATUnit)] None None,Lexical.State 1 []).
Proof. reflexivity. Qed.

Example inner_let_does_not_capture_outer_x :
  free_names (fun _ => false)
    (AEBlock (ABlock [ASLet "x" None AEUnit] (Some (AEPath ["x"] None)))) = [].
Proof. reflexivity. Qed.
Example initializer_sees_outer_x :
  free_names (fun _ => false)
    (AEBlock (ABlock [ASLet "x" None (AEPath ["x"] None)] (Some (AEPath ["x"] None)))) = ["x"].
Proof. reflexivity. Qed.
Example match_binder_does_not_capture_outer_x :
  free_names (fun _ => false)
    (AEMatch AEUnit [(APPath ["x"], AEPath ["x"] None)]) = [].
Proof. reflexivity. Qed.

(* An ordinary binding shadows the implicit prelude in its own module and
   namespace. The negative premise in ScPrelude excludes the outer binding;
   it does not prevent the inner binding from entering scope. *)
Example ordinary_bindings_take_precedence : forall b W p ns n inner visible,
  OrdinaryScope b W p ns n inner -> InScope b W p ns n visible ->
  OrdinaryScope b W p ns n visible.
Proof.
  intros b W p ns n inner visible Inner Visible.
  destruct Visible as [p ns n visible Ordinary | p m ns n visible Module Prelude Export Absent].
  - exact Ordinary.
  - exfalso. exact (Absent inner Inner).
Qed.
Example an_unbound_name_uses_the_prelude : forall b W p m ns n outer,
  module_of b p = Some m -> am_outer m = true ->
  Exports b W (b_prelude b) ns n outer ->
  (forall inner, ~ OrdinaryScope b W p ns n inner) -> InScope b W p ns n outer.
Proof. intros. eapply ScPrelude; eassumption. Qed.

Module Host <: HOST.
  Definition state := unit.
  Definition primitive (_ : program_view) (_ : op) (_ : list value) (s : unit) := (Trap 0, s).
  Definition heap_ok (_ : Heap.hty) (_ : unit) := True.
End Host.
Module Model := Public Host.
Module Reference := Model.Reference.
Definition unit_program : program := Program [(1,EUnit)] [] 0 0 0 1 empty_environment [] [] empty_code_origins.
Definition unit_view := program_of unit_program [] (fun _ => None).
Definition initial : Model.state := Model.World [] (fun _ => None) tt.

Example unit_program_runs : Model.Runs unit_program Model.default_interface initial
    (Model.Result (Model.Returned VUnit) initial).
Proof. exists 1. reflexivity. Qed.
Example type_binding_is_unconditional :
  bind_type empty_environment 7 TUnit = EnvironmentWithAliases [] [(7,TUnit)] [].
Proof. reflexivity. Qed.
Example bool_requires_its_declared_wrapper :
  Reference.truthy unit_view (VTag 8 VUnit) = None.
Proof. reflexivity. Qed.
Example records_are_structural :
  app_subst [(7,TUnit)] (TRecord [("field",TAbs 7)]) = TRecord [("field",TUnit)].
Proof. reflexivity. Qed.
Example machine_identities_do_not_need_nominal_names :
  app_subst [(7,TUnit)] (TRigid 7) = TRigid 7.
Proof. reflexivity. Qed.

(* The oracle plan's N6 (AUDIT-CHANGES #94): a platform constant declared
   with another type than `I32` (`val i32_one: ();` in lib/wasm.moss) does
   not link. Platform.Entry asks the val's type in main's context to be the
   platform's machine type I32, an abstract type symbol, which `()` is not. *)
Example a_unit_platform_constant_is_rejected : forall W P C v w,
  nlook v (c_vals (Platform.entry_view W C)) = Some TUnit -> ~ Platform.Entry W P C (IVal v) (ValueProvision w).
Proof.
  intros W P C v w Ty E. destruct w as [| | |[sort bits|]]; cbn in E; try contradiction. destruct sort; cbn in E; try contradiction.
  destruct E as (t & Ty' & symbol & _ & _ & ->). change (nlook v (c_vals (Platform.entry_view W C)) = Some (TAbs symbol)) in Ty'. rewrite Ty in Ty'. discriminate.
Qed.

(* The previous return bug is rejected by the real elaborator too. *)
From NM Require EaBase EaMain Sx Parse.
Definition never_source :=
  "type Never = |; fn stop(): Never { return; } fn main() { match stop() {}; }".
Definition never_read (p : string) :=
  if String.eqb p "/lib/main.moss" then Some never_source else None.
Example actual_elaborator_rejects_bare_never_return :
  match Parse.load never_read "/" "/lib/main.moss" "/lib/main.moss" with
  | Sx.Good bundle => EaMain.elaborate bundle
  | Sx.Bad message => EaBase.Err message
  end = EaBase.Err "/lib/main.moss: `return` with no value, but the function returns `|`".
Proof. vm_compute. reflexivity. Qed.

Example no_return_without_a_function : forall W P F C exp code t,
  fr_ret F = None -> ~ Ex W P F C (AEReturn (Some AEUnit)) exp code t.
Proof. intros W P F C exp code t NoTarget Related. inversion Related; subst; congruence. Qed.

Definition output_program := Program []
  [(2,FunctorCode [] [] [] [ITy 1] [BType 1 (TRigid 0)] [])]
  0 0 0 0 empty_environment [] [] empty_code_origins.
Definition output_environment :=
  Environment [] [(IFun 3,FunctorClosure 2 None empty_environment None)].
Example fresh_output_meaning_is_exported :
  Reference.apply_functor 6 (program_of output_program [] (fun _ => None))
    output_environment 3 [] [(1,9)] [] [] (Model.default_interface,initial) =
  inl (EnvironmentWithAliases [(9,TRigid 0)] [(1,TRigid 0)] [],
       (Model.default_interface,initial)).
Proof. reflexivity. Qed.

Example captured_interpretations_participate_in_freshness :
  In 9 (context_gens (Cx [] [] [] [(IFn 1,ProvidedFn (FSig [] TUnit) [(7,Some (TAbs 9))])] [])).
Proof. cbn; auto. Qed.
