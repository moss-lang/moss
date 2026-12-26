(* Both roots and their import closures have a unique traversal and scope plan. *)
From Stdlib Require Import List String Bool.
From NM Require AuditBase.
From NM Require Import Audit SourceSnapshot SnapshotLoader.
From NM Require FrontEndComplete Parse Sx.
From NM Require Import AuditFacts.
Import Audit.Input AuditBase.Semantics AuditBase.Semantics.Elaboration ListNotations.
Module L := Audit.Loader.

Lemma collect_unique : forall read todo seen acc ms,
  L.Collect read todo seen acc ms -> forall ns, L.Collect read todo seen acc ns -> ms = ns.
Proof.
  intros read todo seen acc ms C. induction C; intros ns Other; inversion Other; subst; try congruence.
  - now apply IHC.
  - assert (text = text0) by congruence. subst text0.
    assert (f = f0).
    { match goal with
      | A : Syntax.Derives _ f, B : Syntax.Derives _ f0 |- _ =>
        pose proof (FrontEndComplete.parse_moss_complete _ _ A);
        pose proof (FrontEndComplete.parse_moss_complete _ _ B); congruence
      end. }
    subst f0. now apply IHC.
Qed.

Lemma bundled_unique : forall read root prelude entry b c,
  L.Bundled read root prelude entry b -> L.Bundled read root prelude entry c -> b = c.
Proof.
  intros read root prelude entry b c [ms [M B]] [ns [N C]].
  pose proof (collect_unique _ _ _ _ _ M _ N). congruence.
Qed.

Theorem bundled_reachable_agreement : forall read root prelude entry b c,
  L.Bundled read root prelude entry b -> L.Bundled read root prelude entry c ->
  (forall p, Loaded b p <-> Loaded c p) /\
  (forall p, Loaded b p -> module_of b p = module_of c p).
Proof.
  intros read root prelude entry b c B C. rewrite (bundled_unique _ _ _ _ _ _ B C).
  split; intros; reflexivity.
Qed.

Theorem bundled_world_transport : forall read root prelude entry b c W,
  L.Bundled read root prelude entry b -> L.Bundled read root prelude entry c ->
  WorldOf b W -> WorldOf c W.
Proof.
  intros read root prelude entry b c X B C.
  now rewrite (bundled_unique _ _ _ _ _ _ B C).
Qed.

Theorem load_world_complete : forall snapshot prelude entry witness W,
  L.Bundled (source_read snapshot) "/" (path_text prelude) (path_text entry) witness ->
  WorldOf witness W ->
  exists actual, SnapshotLoader.load snapshot prelude entry = Sx.Good actual /\ WorldOf actual W.
Proof.
  intros snapshot prelude entry witness W Bundle World.
  destruct (SnapshotLoader.load_complete _ _ _ _ Bundle) as [actual Run].
  exists actual; split; auto. eapply bundled_world_transport; eauto using SnapshotLoader.load_sound.
Qed.

Theorem bundled_elaborates_in_transport : forall read root prelude entry b c W P,
  L.Bundled read root prelude entry b -> L.Bundled read root prelude entry c ->
  ElaboratesIn b W P -> ElaboratesIn c W P.
Proof.
  intros read root prelude entry b c W P B C.
  now rewrite (bundled_unique _ _ _ _ _ _ B C).
Qed.

Theorem bundled_elaborates_transport : forall read root prelude entry b c P,
  L.Bundled read root prelude entry b -> L.Bundled read root prelude entry c ->
  Elaborates b P -> Elaborates c P.
Proof.
  intros read root prelude entry b c X B C.
  now rewrite (bundled_unique _ _ _ _ _ _ B C).
Qed.

Theorem load_elaborates_complete : forall snapshot prelude entry witness P,
  L.Bundled (source_read snapshot) "/" (path_text prelude) (path_text entry) witness ->
  Elaborates witness P ->
  exists actual, SnapshotLoader.load snapshot prelude entry = Sx.Good actual /\ Elaborates actual P.
Proof.
  intros snapshot prelude entry witness P Bundle Elaborated.
  destruct (SnapshotLoader.load_complete _ _ _ _ Bundle) as [actual Run].
  exists actual; split; auto. eapply bundled_elaborates_transport; eauto using SnapshotLoader.load_sound.
Qed.
