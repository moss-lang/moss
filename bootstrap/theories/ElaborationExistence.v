(* Elaboration existence for source typing at a fixed world. *)
From Stdlib Require Import List Arith Lia String Bool.
From NM Require Import AuditBase Audit BodyTyping EaBase EaNumbering.
Import ListNotations Audit.Input AuditBase.Semantics AuditBase.Semantics.Elaboration.

Local Open Scope nat_scope.

Local Definition placement_slots (ps : list placement_requirement) : list nat :=
  flat_map (fun p => match p with
  | PlaceFunction slot _ _ | PlaceFunctor slot _ _ => [slot]
  | PlaceLayout _ _ _ => []
  end) ps.

Local Definition numbered_placement (p : placement_requirement) : Prop :=
  match p with
  | PlaceLayout F H ns => Numbering F H ns
  | _ => True
  end.

Record PlacementsBetween (lo hi : nat) (ps : list placement_requirement) : Prop := {
  placement_interval : lo <= hi;
  placement_numberings : Forall numbered_placement ps;
  placement_slots_distinct : NoDup (placement_slots ps);
  placement_slots_bounded : Forall (fun s => lo <= s < hi) (placement_slots ps)
}.

Local Lemma placements_empty : forall n, PlacementsBetween n n [].
Proof. intro n; constructor; constructor. Qed.

Local Lemma placements_layout : forall n F H ns,
  Numbering F H ns -> PlacementsBetween n n [PlaceLayout F H ns].
Proof. intros; constructor; cbn [placement_slots numbered_placement]; auto; constructor; auto. Qed.

Local Lemma placements_function : forall n E section,
  PlacementsBetween n (S n) [PlaceFunction n E section].
Proof.
  intros; constructor; cbn [placement_slots numbered_placement]; try lia;
    repeat constructor; cbn; auto; lia.
Qed.

Local Lemma placements_functor : forall n C source,
  PlacementsBetween n (S n) [PlaceFunctor n C source].
Proof.
  intros; constructor; cbn [placement_slots numbered_placement]; try lia;
    repeat constructor; cbn; auto; lia.
Qed.

Local Lemma placements_append : forall a b c ps qs,
  PlacementsBetween a b ps -> PlacementsBetween b c qs ->
  PlacementsBetween a c (ps ++ qs).
Proof.
  intros a b c ps qs [AB PN PD PB] [BC QN QD QB]. constructor; [lia| | |].
  - now apply Forall_app.
  - unfold placement_slots in *. rewrite flat_map_app. apply NoDup_app; auto.
    rewrite Forall_forall in PB, QB. intros s P Q. specialize (PB _ P); specialize (QB _ Q); lia.
  - unfold placement_slots in *. rewrite flat_map_app. apply Forall_app; split;
      rewrite Forall_forall in *; intros s InS; [specialize (PB _ InS)|specialize (QB _ InS)]; lia.
Qed.

Local Lemma placements_layout_cons : forall lo hi F H ns ps,
  Numbering F H ns -> PlacementsBetween lo hi ps ->
  PlacementsBetween lo hi (PlaceLayout F H ns :: ps).
Proof.
  intros. change (PlacementsBetween lo hi ([PlaceLayout F H ns] ++ ps)).
  eapply placements_append; [now apply placements_layout|eassumption].
Qed.

Local Lemma placements_function_cons : forall lo hi code section ps,
  PlacementsBetween (S lo) hi ps ->
  PlacementsBetween lo hi (PlaceFunction lo code section :: ps).
Proof.
  intros. change (PlacementsBetween lo hi ([PlaceFunction lo code section] ++ ps)).
  eapply placements_append; [apply placements_function|eassumption].
Qed.

Local Lemma placements_functor_cons : forall lo hi code origin ps,
  PlacementsBetween (S lo) hi ps ->
  PlacementsBetween lo hi (PlaceFunctor lo code origin :: ps).
Proof.
  intros. change (PlacementsBetween lo hi ([PlaceFunctor lo code origin] ++ ps)).
  eapply placements_append; [apply placements_functor|eassumption].
Qed.

Local Definition numbered_frame (F : frame) (H : option ty) (ns : list name) : frame :=
  renumber_body_frame F (mk_frame_vars (is_some H) ns (map fst (fr_var F))).

Local Lemma numbered_frame_numbering : forall F H ns,
  NoDup ns -> Numbering (numbered_frame F H ns) H ns.
Proof. intros; eapply mk_frame_vars_numbering; [reflexivity|assumption]. Qed.

Local Lemma lookup_local_present : forall A (l : list (name * A)) n,
  slook n l <> None <-> In n (map fst l).
Proof.
  intros A l; induction l as [|[x v] l IH]; intro n; cbn [slook map In].
  - split; [intro H; exact (H eq_refl)|contradiction].
  - destruct (String.eqb_spec n x); subst; [intuition discriminate|].
    rewrite IH. cbn. firstorder congruence.
Qed.

Local Lemma number_from_names : forall ns k, map fst (number_from k ns) = ns.
Proof. induction ns; intro k; cbn [number_from map]; auto. now rewrite IHns. Qed.

Local Lemma suniq_members : forall ns x, In x (suniq ns) <-> In x ns.
Proof.
  intros ns x. unfold suniq. rewrite <- in_rev.
  change (In x (fold_left (fun acc n => if smem n acc then acc else n::acc) ns []) <-> In x ns).
  enough (forall acc,
    In x (fold_left (fun acc n => if smem n acc then acc else n::acc) ns acc) <->
    In x ns \/ In x acc) as Eq.
  { rewrite Eq. cbn; tauto. }
  induction ns as [|n ns IH]; intro acc; cbn [fold_left In]; [tauto|].
  rewrite IH. destruct (smem n acc) eqn:Mem.
  - apply EaTypesSound.smem_spec in Mem. intuition congruence.
  - cbn [In]. tauto.
Qed.

Local Lemma numbered_frame_covers : forall F H ns,
  LocalNamesCovered F (fr_var (numbered_frame F H ns)).
Proof.
  intros F H ns n. unfold Named, numbered_frame, renumber_body_frame; cbn.
  rewrite !lookup_local_present. unfold mk_frame_vars.
  rewrite number_from_names, suniq_members, in_app_iff. tauto.
Qed.

Local Definition expr_places lo hi (p : expression_plan) :=
  forall slots C, PlacementsBetween lo hi (emitted_placements (emit_expr identity_slots slots C p)).
Local Definition block_places lo hi (p : block_plan) :=
  forall slots C, PlacementsBetween lo hi (emitted_placements (emit_block identity_slots slots C p)).
Local Definition arg_places lo hi (ps : list expression_plan) :=
  forall slots C, PlacementsBetween lo hi
    (emitted_placements (emit_each (emit_expr identity_slots slots C) ps)).
Local Definition field_places lo hi (ps : list (fld * expression_plan)) :=
  forall slots C, PlacementsBetween lo hi (emitted_placements
    (emit_each (fun '(n, child) => emit_map (pair n) (emit_expr identity_slots slots C child)) ps)).
Local Definition arm_places lo hi (ps : list (pattern_plan * expression_plan)) :=
  forall slots C, PlacementsBetween lo hi (emitted_placements
    (emit_each (fun '(p, child) => emit_map (pair (emit_pattern slots p))
      (emit_expr identity_slots slots (pattern_scope C p) child)) ps)).
Local Definition bindings_places lo hi (ps : list binding_plan) :=
  forall slots, PlacementsBetween lo hi
    (emitted_placements (emit_flat (emit_bind_item identity_slots slots) ps)).
Local Definition binding_places lo hi (p : binding_plan) :=
  forall slots, PlacementsBetween lo hi (emitted_placements (emit_bind_item identity_slots slots p)).


Local Definition prepared_lambda (d : lambda_body_descriptor block_plan) slot (p : block_plan) :=
  LambdaBodyOf slot (lambda_plan_capture_names d) (lambda_plan_capture_symbols d)
    (lambda_plan_capture_context d) p (lambda_provision_needs d).

Local Lemma prepared_lambda_header : forall W F C ps rt body sg this layout d t slot p,
  TypesLambdaHeader W F C ps rt body sg this layout d t ->
  TypesLambdaHeader W F C ps rt body sg this
    (numbered_frame layout this (map fst ps)) (prepared_lambda d slot p) t.
Proof.
  intros W F C ps rt body sg this layout d t slot p Header.
  destruct Header as [caps capvals Cl Len Distinct Params Ret Capt Context
    Mod Result This Loop History NamedInside NamedOutside Fits Needs Unique].
  apply TLambdaHeader; cbn [prepared_lambda lambda_plan_capture_names lambda_plan_capture_symbols
    lambda_plan_capture_context lambda_provision_needs numbered_frame renumber_body_frame]; try assumption.
  rewrite Forall_forall in NamedInside |- *. intros x Member.
  exact (numbered_frame_covers layout this (map fst ps) x (NamedInside x Member)).
Qed.

Local Lemma numbered_lambda_frame : forall W F C ps rt body sg this layout
    (descriptor : lambda_body_descriptor block_plan) result,
  TypesLambdaHeader W F C ps rt body sg this layout descriptor result ->
  let prepared := numbered_frame layout this (map fst ps) in
  Numbering prepared (fr_this prepared) (map fst ps).
Proof.
  intros * Header.
  destruct Header as [caps capvals Cl Length Distinct Parameters Return Captures Context
    Module Result Receiver Loop History InnerNames OuterNames Fits Needs Unique].
  cbn zeta.
  replace (fr_this (numbered_frame layout this (map fst ps))) with this
    by (change (this = fr_this layout); symmetry; exact Receiver).
  now apply numbered_frame_numbering.
Qed.

Local Definition prepared_link (d : linked_body_descriptor (list binding_plan)) slot (ps : list binding_plan) :=
  LinkedBodyDescriptor (LinkedBodyOf (linked_target_symbol (linked_handle d))
    (linked_provider_symbol (linked_handle d)) slot)
    (linked_target_context d) (linked_provider_context d) (linked_output_roles d)
    (linked_result_reading d) ps.

Local Lemma prepared_link_header : forall W F d items C made slot ps,
  TypesLinkedHeader W F d items C made ->
  TypesLinkedHeader W (numbered_frame F None []) (prepared_link d slot ps) items C made.
Proof.
  intros W F d items C made slot ps Header.
  destruct Header. econstructor; eassumption.
Qed.

Ltac take_emissions lo finish :=
  lazymatch reverse goal with
  | H : forall lo : nat, exists p' hi, _ /\ _ |- _ =>
      let p := fresh "prepared" in let hi := fresh "next" in
      let T := fresh "Typed" in let P := fresh "Placed" in
      destruct (H lo) as (p & hi & T & P); clear H;
      (tryif lazymatch type of P with _ /\ _ => idtac end
       then let A := fresh "Activities" in destruct P as [P A] else idtac);
      take_emissions hi finish
  | _ => finish lo
  end.

Ltac prove_placements :=
  unfold expr_places, block_places, arg_places, field_places, arm_places,
    bindings_places, binding_places in *;
  intros;
  cbn [emit_expr emit_block emit_bind_item emit_map emit_pair emit_only
    require_placement emit_each emit_flat conditional_plan emitted_placements fst snd flat_map map app
     emit_lambda_binding lambda_binding_placements linked_binding_placements
     prepared_lambda prepared_link lambda_occurrence linked_occurrence linked_handle
     lambda_source_body linked_bind_plan identity_slots] in *;
  repeat rewrite app_nil_r in *;
  eauto 8 using placements_empty, placements_append, placements_layout,
    placements_function, placements_functor.

Ltac finish_emission constructor_name hi :=
  eexists; exists hi; split;
    [solve [eapply constructor_name; eassumption]|first [split; [prove_placements|cbn [binding_plan_activities flat_map]; congruence]
           |prove_placements]].
(* Each recursive emission owns a disjoint interval of code slots. The
   source typing and binding classification are preserved as slots change. *)
Local Theorem body_numbered_emission : forall W,
  (forall F C e expected p t, TypesExpr W F C e expected p t ->
      forall lo, exists p' hi, TypesExpr W F C e expected p' t /\ expr_places lo hi p') /\
  (forall F C b expected p t, TypesBlkE W F C b expected p t ->
      forall lo, exists p' hi, TypesBlkE W F C b expected p' t /\ block_places lo hi p') /\
  (forall F C s tl expected p t made, TypesBlk W F C s tl expected p t made ->
      forall lo, exists p' hi, TypesBlk W F C s tl expected p' t made /\ block_places lo hi p') /\
  (forall F C args ts ps, TypesArgs W F C args ts ps ->
      forall lo, exists ps' hi, TypesArgs W F C args ts ps' /\ arg_places lo hi ps') /\
  (forall F C e p, TypesCond W F C e p ->
      forall lo, exists p' hi, TypesCond W F C e p' /\ expr_places lo hi p') /\
  (forall F C e expected p t, TypesBranch W F C e expected p t ->
      forall lo, exists p' hi, TypesBranch W F C e expected p' t /\ expr_places lo hi p') /\
  (forall F C fs expected ts ps, TypesRecordFields W F C fs expected ts ps ->
      forall lo, exists ps' hi, TypesRecordFields W F C fs expected ts ps' /\ field_places lo hi ps') /\
  (forall F C t arms expected ps result, TypesArms W F C t arms expected ps result ->
      forall lo, exists ps' hi, TypesArms W F C t arms expected ps' result /\ arm_places lo hi ps') /\
  (forall F C t arms expected ps heads catch result, TypesArmList W F C t arms expected ps heads catch result ->
      forall lo, exists ps' hi, TypesArmList W F C t arms expected ps' heads catch result /\ arm_places lo hi ps') /\
  (forall F C items ps result F' made, TypesBindItems W F C items ps result F' made ->
      forall lo, exists ps' hi, TypesBindItems W F C items ps' result F' made /\ bindings_places lo hi ps' /\
        flat_map binding_plan_activities ps' = flat_map binding_plan_activities ps) /\
  (forall F C item p result F' made, TypesBindItem W F C item p result F' made ->
      forall lo, exists p' hi, TypesBindItem W F C item p' result F' made /\ binding_places lo hi p' /\
        binding_plan_activities p' = binding_plan_activities p).
Proof.
  intros W. apply body_typing_ind; intros.
  - take_emissions lo ltac:(finish_emission TypesUnit).
  - take_emissions lo ltac:(finish_emission TypesThis).
  - take_emissions lo ltac:(finish_emission TypesLocal).
  - take_emissions lo ltac:(finish_emission TypesBlock).
  - take_emissions lo ltac:(finish_emission TypesIfThen).
  - take_emissions lo ltac:(finish_emission TypesIfElse).
  - take_emissions lo ltac:(finish_emission TypesReturnUnit).
  - take_emissions lo ltac:(finish_emission TypesReturn).
  - take_emissions lo ltac:(finish_emission TypesBreak).
  - take_emissions lo ltac:(finish_emission TypesDefinedCall).
  - take_emissions lo ltac:(finish_emission TypesAbstractCall).
  - take_emissions lo ltac:(finish_emission TypesBareTag).
  - take_emissions lo ltac:(finish_emission TypesTag).
  - take_emissions lo ltac:(finish_emission TypesRecord).
  - take_emissions lo ltac:(finish_emission TypesBareRecord).
  - take_emissions lo ltac:(finish_emission TypesField).
  - take_emissions lo ltac:(finish_emission TypesMatch).
  - take_emissions lo ltac:(finish_emission TypesMethod).
  - take_emissions lo ltac:(finish_emission TypesUnary).
  - take_emissions lo ltac:(finish_emission TypesBinary).
  - take_emissions lo ltac:(finish_emission TypesNumeric).
  - take_emissions lo ltac:(finish_emission TypesGlobalValue).
  - destruct (H lo) as (p' & hi & Ty & Ready).
    pose proof (proj1 (body_typing_renumber W) _ _ _ _ _ _ Ty _
      (numbered_frame_covers layout None [])) as Body.
    exists (PlanConstant (numbered_frame layout None []) p'), hi. split.
    + eapply TypesConstant; eassumption.
    + unfold expr_places in *. intros. cbn [emit_expr require_placement emitted_placements].
      change (PlacementsBetween lo hi ([PlaceLayout (numbered_frame layout None []) None []] ++
        emitted_placements (emit_expr identity_slots (fr_var (numbered_frame layout None [])) (Cx [] [] [] [] []) p'))).
      eapply placements_append; [apply placements_layout, numbered_frame_numbering; constructor|apply Ready].
  - take_emissions lo ltac:(finish_emission TypesBracketedCall).
  - take_emissions lo ltac:(finish_emission TypesBlkCheck).
  - take_emissions lo ltac:(finish_emission TypesTail).
  - take_emissions lo ltac:(finish_emission TypesEmpty).
  - take_emissions lo ltac:(finish_emission TypesLet).
  - take_emissions lo ltac:(finish_emission TypesAssign).
  - take_emissions lo ltac:(finish_emission TypesExprLast).
  - take_emissions lo ltac:(finish_emission TypesExprThen).
  - take_emissions lo ltac:(finish_emission TypesWhile).
  - take_emissions lo ltac:(finish_emission TypesLoop).
  - take_emissions lo ltac:(finish_emission TypesLoopLast).
  - take_emissions lo ltac:(finish_emission TypesBindBlock).
  - take_emissions lo ltac:(finish_emission TypesArgsNil).
  - take_emissions lo ltac:(finish_emission TypesArgsCons).
  - take_emissions lo ltac:(finish_emission TypesBool).
  - take_emissions lo ltac:(finish_emission TypesBranchBlock).
  - take_emissions lo ltac:(finish_emission TypesBranchExpr).
  - take_emissions lo ltac:(finish_emission TypesRecordFieldsEmpty).
  - take_emissions lo ltac:(finish_emission TypesRecordFieldsCons).
  - take_emissions lo ltac:(finish_emission TypesArmsEmpty).
  - take_emissions lo ltac:(finish_emission TypesArmsSome).
  - take_emissions lo ltac:(finish_emission TypesArmOne).
  - take_emissions lo ltac:(finish_emission TypesArmMore).
  - take_emissions lo ltac:(finish_emission TypesBindEmpty).
  - take_emissions lo ltac:(finish_emission TypesBindCons).
  - take_emissions lo ltac:(finish_emission TypesBindType).
  - take_emissions lo ltac:(finish_emission TypesBindValue).
  - take_emissions lo ltac:(finish_emission TypesBindInlineApply).
  - take_emissions lo ltac:(finish_emission TypesBindAbstractApply).
  - take_emissions lo ltac:(finish_emission TypesBindFunctorCopy).
  - destruct plan as [named_plan|occurrence handle].
    + finish_emission TypesBindFunction lo.
    + exists (PlanFunctionBind C f signature (AbstractFunctionForwarder lo handle)), (S lo).
      split; [eapply TypesBindFunction; eassumption|]. split; [|reflexivity].
      unfold binding_places. intros. apply placements_function.
  - take_emissions lo ltac:(finish_emission TypesBindAttached).
  - destruct plan as [occurrence provider_plan].
    exists (PlanWrappedBind (canon C receiver) method (theta_of C arguments) C signature
      (WrappedMethodOf lo provider_plan)), (S lo).
    split; [eapply TypesBindWrapped; eassumption|]. split; [|reflexivity].
    unfold binding_places. intros. apply placements_function.
  - destruct (H (S lo)) as (p' & hi & Ty & Ready).
    pose proof (proj1 (proj2 (body_typing_renumber W)) _ _ _ _ _ _ Ty _
      (numbered_frame_covers layout None (map fst ps))) as Body.
    exists (PlanFunctionLambda C f signature (map fst ps)
      (numbered_frame layout None (map fst ps)) (prepared_lambda provider lo p')), hi.
    split.
    + eapply TypesBindFunctionLambda; try eassumption.
      * now apply prepared_lambda_header.
    + split; [|reflexivity].
      unfold binding_places, block_places in *. intros.
      cbn [emit_bind_item emit_lambda_binding lambda_binding_placements prepared_lambda
        lambda_occurrence lambda_source_body identity_slots emitted_placements].
      apply placements_layout_cons.
      * exact (numbered_lambda_frame _ _ _ _ _ _ _ _ _ _ _ t).
      * apply placements_function_cons, Ready.
  - destruct (H (S lo)) as (p' & hi & Ty & Ready).
    pose proof (proj1 (proj2 (body_typing_renumber W)) _ _ _ _ _ _ Ty _
      (numbered_frame_covers layout (Some receiver) (map fst ps))) as Body.
    exists (PlanMethodLambda (canon C receiver) method (theta_of C arguments) C signature (map fst ps)
      (numbered_frame layout (Some receiver) (map fst ps)) (prepared_lambda provider lo p')), hi.
    split.
    + eapply TypesBindMethodLambda; try eassumption.
      * now apply prepared_lambda_header.
    + split; [|reflexivity].
      unfold binding_places, block_places in *. intros.
      cbn [emit_bind_item emit_lambda_binding lambda_binding_placements prepared_lambda
        lambda_occurrence lambda_source_body identity_slots emitted_placements].
      apply placements_layout_cons.
      * exact (numbered_lambda_frame _ _ _ _ _ _ _ _ _ _ _ t0).
      * apply placements_function_cons, Ready.
  - rename H into PrepareItems.
    destruct (PrepareItems (S lo)) as (ps' & hi & Ty & Ready & Activities).
    destruct (body_typing_renumber W) as (_ & _ & _ & _ & _ & _ & _ & _ & _ & RenumberItems & _).
    pose proof (RenumberItems _ _ _ _ _ _ _ Ty _ (numbered_frame_covers layout None [])) as Body.
    exists (PlanFunctorClosure C (numbered_frame layout None []) (prepared_link descriptor lo ps')
      selected provider_needs0), hi. split.
    + eapply TypesBindClosure; cbn [prepared_link linked_handle linked_target_symbol linked_provider_symbol
        linked_target_context linked_provider_context linked_result_reading linked_bind_plan]; try eassumption.
      * now apply prepared_link_header.
      * unfold FamilyBindPlans in *. now rewrite Activities.
    + split; [|reflexivity]. unfold binding_places, bindings_places in *. intros.
      cbn [emit_bind_item linked_binding_placements prepared_link linked_handle linked_occurrence
        linked_bind_plan identity_slots emitted_placements].
      apply placements_layout_cons; [apply numbered_frame_numbering; constructor|].
      apply placements_functor_cons, Ready.
Qed.

(* A source world has finitely many declaration symbols. Enumerate reachable
   files by the acyclicity rank, then enumerate declarations in those files. *)
Local Definition imports_from (b : bundle) (p : string) : list string :=
  match module_of b p with
  | Some m => map fst (scope_dependencies b m)
  | None => []
  end.

Local Fixpoint paths_through (b : bundle) (n : nat) : list string :=
  match n with
  | 0 => b_entry b :: (if String.eqb (b_prelude b) ""%string then [] else [b_prelude b])
  | S k => let earlier := paths_through b k in earlier ++ flat_map (imports_from b) earlier
  end.

Local Lemma paths_sound : forall b n p, In p (paths_through b n) -> Loaded b p.
Proof.
  intros b n; induction n as [|n IH]; simpl; intros p Member.
  - destruct Member as [<-|Member]; [constructor|].
    destruct (String.eqb_spec (b_prelude b) ""%string); [contradiction|].
    destruct Member as [<-|[]]. apply LoadPrelude. assumption.
  - apply in_app_or in Member as [Earlier|Next]; [auto|].
    apply in_flat_map in Next as (q & Earlier & Import).
    unfold imports_from in Import. destruct (module_of b q) eqn:Module; [|contradiction].
    apply in_map_iff in Import as ([t imp] & <- & Found).
    eapply LoadImport; eauto.
Qed.

Local Lemma paths_mono : forall b n k p,
  n <= k -> In p (paths_through b n) -> In p (paths_through b k).
Proof.
  intros b n k p Le Member. induction Le; [assumption|].
  cbn [paths_through]. apply in_or_app; auto.
Qed.

Local Lemma paths_complete : forall b W, WorldOf b W ->
  exists ps, forall p, In p ps <-> Loaded b p.
Proof.
  intros b W World. destruct (@wo_acyclic b W World) as [rank Rank].
  exists (paths_through b (rank (b_entry b) + rank (b_prelude b))). intro p. split; [apply paths_sound|].
  intro LoadedP.
  assert (Bounded : exists n, (n + rank p <= rank (b_entry b) + rank (b_prelude b)) /\ In p (paths_through b n)).
  { induction LoadedP as [|Pre|p m t imp LoadedP [n [Bound Earlier]] Module Import].
    - exists 0. split; [lia|now left].
    - exists 0. split; [lia|]. cbn [paths_through]. right.
      destruct (String.eqb_spec (b_prelude b) ""%string); [contradiction|now left].
    - exists (S n). split.
      + specialize (Rank p m t imp LoadedP Module Import). lia.
      + cbn [paths_through]. apply in_or_app; right. apply in_flat_map.
        exists p. split; [assumption|].
        unfold imports_from. rewrite Module. exact (in_map fst _ _ Import). }
  destruct Bounded as (n & Bound & Member). eapply paths_mono; [|exact Member]. lia.
Qed.

Local Definition under (its : list aitem) (d : decl) : decl :=
  Decl (d_mod d) (d_ast d) (its ++ d_assumes d).

Local Fixpoint declarations_at (p : string) (d : adecl) : list decl :=
  match d with
  | ADAssume its inner => map (under its) (flat_map (declarations_at p) inner)
  | _ => [Decl p d []]
  end.

Local Lemma occurs_enumerated : forall p ds asm d,
  OccursIn ds asm d ->
  In (Decl p d asm) (flat_map (declarations_at p) ds).
Proof.
  intros p ds asm d Occurs. induction Occurs as [ds d Member Leaf|ds its inner asm d Member Occurs IH].
  - apply in_flat_map. exists d; split; [assumption|]. destruct d; simpl; auto.
    exfalso. eapply Leaf; reflexivity.
  - apply in_flat_map. exists (ADAssume its inner); split; [assumption|].
    cbn [declarations_at]. exact (in_map (under its) _ _ IH).
Qed.

Local Lemma occurs_weaken : forall ds es asm d,
  incl ds es -> OccursIn ds asm d -> OccursIn es asm d.
Proof.
  intros ds es asm d Incl Occurs. destruct Occurs;
    [apply OccHere|eapply OccNested]; eauto.
Qed.

Local Lemma adecl_deep_ind : forall (P : adecl -> Prop),
  (forall its inner, Forall P inner -> P (ADAssume its inner)) ->
  (forall d, (forall its inner, d <> ADAssume its inner) -> P d) ->
  forall d, P d.
Proof.
  intros P Assume Leaf. fix IH 1. intro d. destruct d; try (apply Leaf; discriminate).
  apply Assume. induction l0 as [|d ds Tail]; constructor; auto.
Qed.

Local Lemma enumerated_occurs : forall p d candidate,
  In candidate (declarations_at p d) ->
  d_mod candidate = p /\ OccursIn [d] (d_assumes candidate) (d_ast candidate).
Proof.
  intro p. apply (adecl_deep_ind (fun d => forall candidate, In candidate (declarations_at p d) ->
    d_mod candidate = p /\ OccursIn [d] (d_assumes candidate) (d_ast candidate))).
  - intros its inner IH candidate Member. cbn [declarations_at] in Member.
    apply in_map_iff in Member as (row & <- & Found).
    apply in_flat_map in Found as (child & Parent & Child).
    rewrite Forall_forall in IH.
    destruct (IH child Parent row Child) as [Module Occurs].
    split; [exact Module|]. cbn [under d_assumes d_ast].
    eapply OccNested; [now left|]. eapply occurs_weaken; [|exact Occurs].
    intros x [<-|[]]. exact Parent.
  - intros d Leaf candidate Member. destruct d;
      try (exfalso; eapply Leaf; reflexivity);
      destruct Member as [<-|[]]; split; try reflexivity; apply OccHere; cbn; solve [now left|discriminate].
Qed.

Local Definition declarations_in (b : bundle) (p : string) : list decl :=
  match module_of b p with
  | Some m => flat_map (declarations_at p) (f_decls (am_file m))
  | None => []
  end.

Local Lemma declarations_enumerated : forall b W, WorldOf b W ->
  exists ds, forall d, In d ds <-> Declared b d.
Proof.
  intros b W World. destruct (paths_complete b W World) as [ps Paths].
  exists (flat_map (declarations_in b) ps). intro d. rewrite in_flat_map. split.
  - intros (p & Path & Decl). unfold declarations_in in Decl.
    destruct (module_of b p) eqn:Module; [|contradiction].
    apply in_flat_map in Decl as (root & InRoot & Child).
    destruct (enumerated_occurs _ _ _ Child) as [Location Occurs].
    unfold Declared. rewrite Location. split; [now apply Paths|].
    eexists. split; [eassumption|].
    eapply occurs_weaken; [|exact Occurs]. intros x [<-|[]]. exact InRoot.
  - intros (LoadedP & m & Module & Occurs).
    exists (d_mod d); split; [now apply Paths|].
    unfold declarations_in. rewrite Module.
    destruct d. now apply occurs_enumerated.
Qed.

Local Lemma world_symbol_bound : forall b W, WorldOf b W ->
  exists bound, forall s d, w_decl W s = Some d -> s < bound.
Proof.
  intros b W World. destruct (declarations_enumerated b W World) as [ds Enums].
  assert (Finite : forall candidates, incl candidates ds ->
      exists bound, forall s d, In d candidates -> w_decl W s = Some d -> s < bound).
  { intro candidates; induction candidates as [|d rest IH]; intro Incl.
    - exists 0. contradiction.
    - destruct IH as [bound Bound]; [intros y InY; apply Incl; now right|].
      destruct (kind_of (d_ast d)) eqn:Kind.
      + destruct (@wo_decl_complete b W World d) as (s & _ & Unique).
        { apply Enums, Incl. now left. }
        { rewrite Kind. discriminate. }
        exists (Nat.max (S s) bound). intros x row [<-|Found] Read.
        * specialize (Unique x Read). lia.
        * specialize (Bound x row Found Read). lia.
      + exists bound. intros x row [<-|Found] Read.
        * destruct (@wo_decl_sound b W World _ _ Read) as (_ & HasKind). contradiction.
        * eauto. }
  destruct (Finite ds (incl_refl ds)) as (bound & Bound).
  exists bound. intros s d Read. eapply Bound; [apply Enums|exact Read].
  exact (proj1 (@wo_decl_sound b W World _ _ Read)).
Qed.

Local Lemma prepare_function : forall W f d receiver n parameters body plan lo,
  NoDup parameters -> TypesFunction W f d receiver n parameters body plan ->
  exists prepared hi, TypesFunction W f d receiver n parameters body prepared /\
    Numbering (function_layout prepared) (function_receiver prepared) parameters /\
    PlacementsBetween lo hi (emitted_placements (emit_function identity_slots parameters prepared)).
Proof.
  intros W f d receiver n parameters body [C needs this sig F code result] lo Distinct Typed.
  cbn [TypesFunction function_context function_needs function_receiver function_signature
    function_layout function_body function_result function_parameters] in Typed.
  destruct Typed as (Formal & Receiver & Signature & Module & Return & This & Loop & Fresh & Applying & Pins & Body).
  destruct (proj1 (proj2 (body_numbered_emission W)) _ _ _ _ _ _ Body lo) as (prepared & hi & Ty & Placed).
  pose proof (proj1 (proj2 (body_typing_renumber W)) _ _ _ _ _ _ Ty _
    (numbered_frame_covers F this parameters)) as Covered.
  exists (FunctionPlan C needs this sig (numbered_frame F this parameters) prepared result), hi.
  split; [|split; [now apply numbered_frame_numbering|]].
  - cbn [TypesFunction numbered_frame renumber_body_frame function_context function_needs
      function_receiver function_signature function_layout function_body function_result function_parameters].
    repeat first [assumption|split].
  - unfold emit_function, block_emission. cbn [function_body]. apply Placed.
Qed.

Local Lemma prepare_constant : forall W d annotation initial plan lo,
  TypesConstantInitializer W d annotation initial plan ->
  exists prepared hi, TypesConstantInitializer W d annotation initial prepared /\
    Numbering (constant_layout prepared) None [] /\
    PlacementsBetween lo hi (emitted_placements (emit_constant identity_slots prepared)).
Proof.
  intros W d annotation initial [F code declared actual] lo Typed.
  cbn [TypesConstantInitializer constant_layout constant_body constant_declared constant_actual] in Typed.
  destruct Typed as (Assumes & TypeRead & Body & Fits & Module & Return & This & Loop & Fresh & Applying & Pins).
  destruct (proj1 (body_numbered_emission W) _ _ _ _ _ _ Body lo) as (prepared & hi & Ty & Placed).
  pose proof (proj1 (body_typing_renumber W) _ _ _ _ _ _ Ty _
    (numbered_frame_covers F None [])) as Covered.
  exists (ConstantPlan (numbered_frame F None []) prepared declared actual), hi.
  split; [|split; [apply numbered_frame_numbering; constructor|]].
  - cbn [TypesConstantInitializer numbered_frame renumber_body_frame
      constant_layout constant_body constant_declared constant_actual].
    repeat first [assumption|split].
  - unfold emit_constant, expression_emission. cbn [constant_body]. apply Placed.
Qed.

Local Definition FunctionRowsIn (P : program) (rows : list (nat * expr)) : Prop :=
  forall s body, In (s, body) rows -> body_of P s = Some body.

Local Definition DeclarationTranslated (W : world) (P : program) (s : nat) : Prop :=
  FunctionPlanAt W P identity_slots s /\ DeclFormsWith W (ConstantPlanAt W P identity_slots) s.

Local Lemma prepare_declaration : forall b W s lo,
  SourceTyped b W ->
  exists rows ps hi,
    incl (map fst rows) [s] /\ NoDup (map fst rows) /\ PlacementsBetween lo hi ps /\
    forall P, FunctionRowsIn P rows -> placements_in W P ps -> DeclarationTranslated W P s.
Proof.
  intros b W s lo Typed.
  pose proof (source_functions _ _ Typed s) as Fn.
  pose proof (source_declarations _ _ Typed s) as Form.
  destruct (w_decl W s) as [d|] eqn:Read.
  2: { exists [], [], lo. split; [apply incl_nil_l|]. split; [constructor|].
       split; [apply placements_empty|]. intros P _ _. split.
       - intros * Read' Ast'. congruence.
       - intros d Read'. congruence. }
  specialize (Form d Read).
  destruct (d_ast d) as [| | | | |n ann initial|receiver n params ann body| | | |] eqn:Ast.
  all: try solve [exists [], [], lo; split; [apply incl_nil_l|]; split; [constructor|];
    split; [apply placements_empty|]; intros P _ _;
    split; [intros * OtherRead OtherAst; congruence|
      intros other OtherRead; assert (other = d) by congruence; subst other; rewrite Ast; exact Form]].
  - destruct Form as [TypeRead Init].
    destruct initial as [initial|].
    + destruct (Init initial eq_refl) as [plan Ty].
      destruct (prepare_constant _ _ _ _ _ lo Ty) as (ready & hi & Ty' & Numbered & Placed).
      exists [], (emitted_placements (emit_constant identity_slots ready)), hi.
      split; [apply incl_nil_l|]. split; [constructor|]. split; [exact Placed|].
      intros P _ PlacedIn. split.
      * intros * Read' Ast'. congruence.
      * intros d' Read'. assert (d' = d) by congruence. subst d'.
        rewrite Ast. split; [exact TypeRead|]. intros e [= <-]. exists ready. split; [exact Ty'|split; assumption].
    + exists [], [], lo. split; [apply incl_nil_l|]. split; [constructor|].
      split; [apply placements_empty|]. intros P _ _. split.
      * intros * Read' Ast'. congruence.
      * intros d' Read'. assert (d' = d) by congruence. subst d'.
        rewrite Ast. split; [exact TypeRead|discriminate].
  - destruct body as [body|].
    + destruct (Fn _ _ _ _ _ _ Read Ast) as (Distinct & plan & Ty).
      destruct (prepare_function _ _ _ _ _ _ _ _ lo Distinct Ty) as (ready & hi & Ty' & Numbered & Placed).
      set (output := emit_function identity_slots (map fst params) ready).
      exists [(s, emitted_code output)], (emitted_placements output), hi.
      split; [apply incl_refl|]. split; [repeat constructor; tauto|]. split; [exact Placed|].
      intros P Bodies PlacedIn. split.
      * intros other * Read' Ast'. assert (other = d) by congruence. subst other.
        rewrite Ast in Ast'. injection Ast' as <- <- <- <- <-.
        exists ready. split; [exact Ty'|]. unfold TranslatesFunction. fold output.
        split; [exact Numbered|]. split; [exact PlacedIn|]. apply Bodies. now left.
      * intros d' Read'. assert (d' = d) by congruence. subst d'.
        rewrite Ast. destruct receiver; exact Form.
    + exists [], [], lo. split; [apply incl_nil_l|]. split; [constructor|].
      split; [apply placements_empty|]. intros P _ _. split.
      * intros * Read' Ast'. congruence.
      * intros d' Read'. assert (d' = d) by congruence. subst d'.
        rewrite Ast. destruct receiver; exact Form.
Qed.

Local Lemma prepare_declarations : forall b W symbols lo,
  SourceTyped b W -> NoDup symbols ->
  exists rows ps hi,
    incl (map fst rows) symbols /\ NoDup (map fst rows) /\ PlacementsBetween lo hi ps /\
    forall P, FunctionRowsIn P rows -> placements_in W P ps ->
      forall s, In s symbols -> DeclarationTranslated W P s.
Proof.
  intros b W symbols; induction symbols as [|s rest IH]; intros lo Typed Distinct.
  - exists [], [], lo. split; [apply incl_nil_l|]. split; [constructor|].
    split; [apply placements_empty|]. contradiction.
  - inversion Distinct as [|? ? Outside Rest]; subst.
    destruct (prepare_declaration b W s lo Typed) as (head & p & mid & Head & HeadUnique & Placed & TranslateHead).
    destruct (IH mid Typed Rest) as (tail & q & hi & Tail & TailUnique & PlacedRest & TranslateTail).
    exists (head ++ tail), (p ++ q), hi. rewrite map_app. split.
    + intros x Member. apply in_app_or in Member as [InHead|InTail].
      * specialize (Head x InHead). cbn in Head. destruct Head as [<-|[]]. now left.
      * right. now apply Tail.
    + split.
      * apply NoDup_app; try assumption. intros x InHead InTail.
        specialize (Head x InHead). cbn in Head. destruct Head as [<-|[]]. auto.
      * split; [eapply placements_append; eassumption|].
        intros P Bodies PlacedIn x [<-|InTail].
        all: apply Forall_app in PlacedIn as [PlacedHead PlacedTail].
        -- apply TranslateHead; [|exact PlacedHead].
           intros key code Member. apply Bodies, in_or_app. now left.
        -- eapply TranslateTail; [|exact PlacedTail|exact InTail].
           intros key code Member. apply Bodies, in_or_app. now right.
Qed.

Local Definition placement_rows {A} (select : placement_requirement -> option A)
    (ps : list placement_requirement) : list (nat * A) :=
  flat_map (fun p =>
    match p, select p with
    | PlaceFunction s _ _, Some v | PlaceFunctor s _ _, Some v => [(s, v)]
    | _, _ => []
    end) ps.

Local Lemma placement_rows_keys : forall A (select : placement_requirement -> option A) ps,
  incl (map fst (placement_rows select ps)) (placement_slots ps) /\
  (NoDup (placement_slots ps) -> NoDup (map fst (placement_rows select ps))).
Proof.
  intros A select ps. induction ps as [|p ps [Included Distinct]].
  - split; [apply incl_refl|auto].
  - destruct p; cbn [placement_rows placement_slots flat_map]; try exact (conj Included Distinct).
    all: destruct (select _) eqn:Selected; cbn [app map]; split.
    all: try solve [intros k Member; right; now apply Included
      |intros k [<-|Member]; [now left|right; now apply Included]
      |intro Unique; inversion Unique; auto
      |intro Unique; inversion Unique; subst; constructor; [intro Member; eauto|auto]].
Qed.

Local Lemma placement_rows_member : forall A (select : placement_requirement -> option A) ps p s v,
  In p ps -> In s (placement_slots [p]) -> select p = Some v -> In (s, v) (placement_rows select ps).
Proof.
  intros A select ps p s v Member HasSlot Selected.
  apply in_flat_map. exists p. split; [assumption|].
  destruct p; cbn in HasSlot; try contradiction; destruct HasSlot as [<-|[]]; rewrite Selected; now left.
Qed.

Local Definition function_rows := placement_rows (fun p =>
  match p with PlaceFunction _ code _ => Some code | _ => None end).
Local Definition functor_rows := placement_rows (fun p =>
  match p with PlaceFunctor _ code _ => Some code | _ => None end).
Local Definition lambda_rows := placement_rows (fun p =>
  match p with PlaceFunction _ _ section => section | _ => None end).
Local Definition link_rows := placement_rows (fun p =>
  match p with PlaceFunctor _ _ source => Some source | _ => None end).

Local Definition assemble (metadata : program) (rows : list (nat * expr)) ps :=
  Program (rows ++ function_rows ps) (functor_rows ps)
    (program_bool metadata) (program_true metadata) (program_false metadata) (program_main metadata)
    (program_environment metadata) (program_unsupported metadata) (program_platform metadata)
    (CodeOrigins (lambda_rows ps) (link_rows ps)).

Local Lemma nlook_unique_member : forall A (rows : list (nat * A)) s v,
  NoDup (map fst rows) -> In (s, v) rows -> nlook s rows = Some v.
Proof.
  intros A rows. induction rows as [|[k value] rows IH]; intros s v Unique Member; [contradiction|].
  inversion Unique as [|? ? Absent Rest]; subst. cbn [nlook].
  destruct (Nat.eqb_spec s k) as [->|Different].
  - destruct Member as [Equal|Tail]; [congruence|].
    exfalso. apply Absent. exact (in_map fst _ _ Tail).
  - apply IH; [assumption|]. destruct Member as [Equal|Tail]; [congruence|assumption].
Qed.

Local Lemma assemble_placements : forall W metadata rows lo hi ps,
  (forall s d, w_decl W s = Some d -> s < lo) ->
  Forall (fun s => s < lo) (map fst rows) -> NoDup (map fst rows) ->
  PlacementsBetween lo hi ps ->
  FunctionRowsIn (assemble metadata rows ps) rows /\ placements_in W (assemble metadata rows ps) ps.
Proof.
  intros W metadata rows lo hi ps Bound DeclarationSlots Unique [Interval Layouts Generated Range].
  assert (DistinctFunctions : NoDup (map fst (rows ++ function_rows ps))).
  { rewrite map_app. apply NoDup_app; [exact Unique| |].
    - apply placement_rows_keys, Generated.
    - intros s Declared Allocated.
      apply placement_rows_keys in Allocated.
      rewrite Forall_forall in DeclarationSlots, Range.
      specialize (DeclarationSlots s Declared). specialize (Range s Allocated). lia. }
  split.
  - intros s body Member. apply nlook_unique_member; [exact DistinctFunctions|].
    apply in_or_app. now left.
  - unfold placements_in. rewrite Forall_forall in Layouts, Range |- *.
    assert (IsFresh : forall p s, In p ps -> In s (placement_slots [p]) -> Fresh W s).
    { intros p s Member Slot. unfold Fresh. destruct (w_decl W s) as [d|] eqn:Read; [|reflexivity].
      assert (GeneratedSlot : In s (placement_slots ps)).
      { unfold placement_slots in *. apply in_flat_map. exists p. split; [exact Member|].
        cbn [flat_map] in Slot. now rewrite app_nil_r in Slot. }
      specialize (Bound _ _ Read). specialize (Range _ GeneratedSlot). lia. }
    intros p Member. specialize (IsFresh p).
    assert (Slot : forall s, In s (placement_slots [p]) -> Fresh W s) by auto.
    destruct p as [s code section|s code origin|F H names]; cbn [placement_in].
    + split; [apply Slot; now left|]. split.
      * apply nlook_unique_member; [exact DistinctFunctions|].
        apply in_or_app; right. eapply placement_rows_member; [exact Member|now left|reflexivity].
      * destruct section as [reads|]; [|exact I].
        apply nlook_unique_member; [apply placement_rows_keys, Generated|].
        eapply placement_rows_member; [exact Member|now left|reflexivity].
    + split; [apply Slot; now left|]. split.
      * apply nlook_unique_member; [apply placement_rows_keys, Generated|].
        eapply placement_rows_member; [exact Member|now left|reflexivity].
      * apply nlook_unique_member; [apply placement_rows_keys, Generated|].
        eapply placement_rows_member; [exact Member|now left|reflexivity].
    + exact (Layouts _ Member).
Qed.

(* These are the parts of a program which elaboration reads without producing.
   The environment's keys are checked here and its values are checked by linking. *)
Definition EntryMetadata (b : bundle) (W : world) (P : program) : Prop :=
  SourceMain b W (program_main P) /\
  (exists C ns types entries, CtxOf W (program_main P) C ns /\
     program_environment P = Environment types entries /\ map fst entries = map (rkey_of C) ns) /\
  (BooleanTags W (program_bool P) (program_true P) (program_false P) \/
   ((forall s, ~ LangItem W LIBool s) /\ program_bool P = 0 /\ program_true P = 0 /\ program_false P = 0)).

Theorem typing_elaborates_with_metadata : forall b W metadata,
  SourceTyped b W -> EntryMetadata b W metadata ->
  exists P, ElaboratesIn b W P /\
    program_main P = program_main metadata /\ program_environment P = program_environment metadata /\
    program_platform P = program_platform metadata /\ program_unsupported P = program_unsupported metadata.
Proof.
  intros b W metadata Typed ((Scope & Main) & EnvironmentKeys & Boolean).
  pose proof (source_world _ _ Typed) as World.
  destruct (world_symbol_bound b W World) as [bound Bound].
  pose proof (seq_NoDup bound 0) as Distinct.
  destruct (prepare_declarations b W (seq 0 bound) bound Typed Distinct)
    as (rows & ps & hi & Included & Unique & Placed & Translated).
  assert (Range : Forall (fun s => s < bound) (map fst rows)).
  { apply Forall_forall. intros s Member. apply Included, in_seq in Member. lia. }
  destruct (assemble_placements W metadata rows bound hi ps Bound Range Unique Placed)
    as (Bodies & Placements).
  set (P := assemble metadata rows ps).
  assert (AtSymbol : forall s d, w_decl W s = Some d -> DeclarationTranslated W P s).
  { intros s d Read. apply Translated; [exact Bodies|exact Placements|].
    apply in_seq. specialize (Bound _ _ Read). lia. }
  exists P. split; [|repeat split].
  exists identity_slots. unfold ElaboratesWith. split; [exact World|]. split.
  - intros f d receiver n parameters annotation body Read Ast.
    exact (proj1 (AtSymbol f d Read)).
  - split; [exact Scope|]. split; [exact Main|]. split; [exact EnvironmentKeys|].
    split; [exact Boolean|]. split; [exact (source_language_items _ _ Typed)|].
    split; [exact (source_assumptions _ _ Typed)|].
    intros s d Read. exact (proj2 (AtSymbol s d Read) d Read).
Qed.

Local Lemma boolean_metadata : forall W, LangItemsFormed W ->
  exists b t f, BooleanTags W b t f \/
    ((forall s, ~ LangItem W LIBool s) /\ b = 0 /\ t = 0 /\ f = 0).
Proof.
  intros W Formed.
  assert (Choice : (exists s, LangItem W LIBool s) \/ (forall s, ~ LangItem W LIBool s)).
  { cbn [LangItem lang_item_key]. unfold LangSym, LibraryModule.
    destruct (w_library W) as [dir|].
    - destruct (w_scope W (dir ++ "bool" ++ ".moss")%string NSName "Bool"%string) as [[symbol|module]|] eqn:Scope.
      + destruct (w_decl W symbol) as [declaration|] eqn:Declared.
        * left. exists symbol, declaration, (dir ++ "bool" ++ ".moss")%string. auto.
        * right. intros s (d & path & Read & -> & Found). rewrite Scope in Found. injection Found as <-. congruence.
      + right. intros s (d & path & Read & -> & Found). congruence.
      + right. intros s (d & path & Read & -> & Found). congruence.
    - right. intros s (d & path & Read & Impossible & Found). contradiction. }
  destruct Choice as [(b & Bool)|Absent].
  - destruct (Formed _ Bool) as (t & f & TrueTag & FalseTag & _).
    exists b, t, f. left. repeat split; assumption.
  - exists 0, 0, 0. right. auto.
Qed.

Theorem typing_elaborates : forall b W,
  SourceTyped b W -> exists P, ElaboratesIn b W P.
Proof.
  intros b W Typed. destruct (source_main _ _ Typed) as (entry & Scope & d & n & annotation & body & Read & Ast).
  destruct (source_functions _ _ Typed entry _ _ _ _ _ _ Read Ast) as (_ & plan & Ty).
  destruct Ty as [Formal _].
  destruct (boolean_metadata W (source_language_items _ _ Typed)) as (btag & truth & falsity & Boolean).
  (* Elaboration only checks the ordered keys. The linking judgment
     constrains the values and the remaining platform data. *)
  set (entries := map (fun need => (rkey_of (function_context plan) need, ValueProvision VUnit)) (function_needs plan)).
  set (metadata := Program [] [] btag truth falsity entry (Environment [] entries) [] [] empty_code_origins).
  assert (Metadata : EntryMetadata b W metadata).
  { split; [split; [exact Scope|eauto 8]|]. split; [|exact Boolean].
    exists (function_context plan), (function_needs plan), [], entries. split; [exact Formal|].
    split; [reflexivity|]. unfold entries. now rewrite map_map. }
  destruct (typing_elaborates_with_metadata b W metadata Typed Metadata) as (P & Elaborated & _).
  now exists P.
Qed.

Local Lemma numbered_parameters_distinct : forall F receiver parameters,
  Numbering F receiver parameters -> NoDup parameters.
Proof.
  intros F receiver parameters (_ & _ & _ & Numbered).
  apply NoDup_nth_error. intros i j Present Same.
  apply nth_error_Some in Present.
  destruct (nth_error parameters i) as [name|] eqn:AtI; [|contradiction].
  pose proof (Numbered i name AtI) as SlotI.
  pose proof (Numbered j name (eq_sym Same)) as SlotJ.
  destruct receiver; congruence.
Qed.

(* Every successful elaboration carries the source typing evidence,
   including distinct parameters from its slot numbering. *)
Theorem elaboration_implies_typing : forall b W P,
  ElaboratesIn b W P -> SourceTyped b W.
Proof.
  intros b W P (resolve & World & Functions & Scope & Main & _ & _ & Language & Assumptions & Forms).
  constructor.
  - exact World.
  - exists (program_main P). now split.
  - exact Language.
  - exact Assumptions.
  - intros f d receiver n parameters annotation body Read Syntax.
    destruct (Functions _ _ _ _ _ _ _ Read Syntax _ _ _ _ _ _ Read Syntax)
      as (plan & Typed & Numbered & _).
    split; [eapply numbered_parameters_distinct; exact Numbered|now exists plan].
  - intros s d Read. specialize (Forms s d Read).
    destruct (d_ast d); try exact Forms.
    destruct Forms as [TypeRead Initializer]. split; [exact TypeRead|].
    intros initial Present.
    destruct (Initializer initial Present) as (plan & Typed & _).
    now exists plan.
Qed.
