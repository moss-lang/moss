(* Loading source files directly into typed syntax. The driver supplies
   the file reads, and the public build supplies a finite snapshot. *)
From Stdlib Require Import List String Bool Arith Lia.
From NM Require Import Audit SourceSnapshot SnapshotLoaderBound.
From NM Require Sx Parse FrontEnd FrontEndComplete.
Import ListNotations.
Module I := Audit.Input.
Module L := Audit.Loader.
Local Open Scope string_scope.
Local Open Scope list_scope.

Fixpoint walk (fuel : nat) (read : string -> option string) (root prelude : string)
    (todo seen : list string) (acc : list I.amodule) : Sx.res (list I.amodule) :=
  match fuel with
  | 0 => Sx.Bad "bundle: too many modules"
  | S fuel =>
      match todo with
      | [] => Sx.Good (rev acc)
      | path :: todo =>
          if existsb (String.eqb path) seen then walk fuel read root prelude todo seen acc
          else match read path with
            | None => Sx.Bad ("bundle: " ++ path ++ ": OSError: cannot read")
            | Some text => match Parse.parse_moss text with
                | Sx.Bad message => Sx.Bad ("bundle: " ++ path ++ ": " ++ message)
                | Sx.Good ast =>
                    walk fuel read root prelude (L.targets path ast ++ todo)
                      (path :: seen) (I.AModule path false [] ast :: acc)
                end
            end
      end
  end.

Lemma walk_sound : forall fuel read root prelude todo seen acc ms,
  walk fuel read root prelude todo seen acc = Sx.Good ms ->
  L.Collect read todo seen acc ms.
Proof.
  induction fuel as [|fuel IH]; intros read root prelude todo seen acc ms Run; [discriminate|].
  cbn [walk] in Run. destruct todo as [|p todo].
  - injection Run as <-. constructor.
  - destruct (existsb (String.eqb p) seen) eqn:Seen.
    + apply L.Seen; [exact Seen|eapply IH; eassumption].
    + destruct (read p) as [text|] eqn:Read; [|discriminate].
      destruct (Parse.parse_moss text) as [f|] eqn:Parsed; [|discriminate].
      eapply L.Fresh; [exact Seen|exact Read|exact (FrontEnd.parse_moss_sound _ _ Parsed)|].
      eapply IH; eassumption.
Qed.

Section Bounds.
Variable snapshot : source.
Variables root prelude : string.
Local Strategy opaque [source_read Parse.parse_moss].

Theorem walk_stable : forall fuel todo seen acc extra,
  work_potential snapshot todo seen < fuel ->
  walk (fuel + extra) (source_read snapshot) root prelude todo seen acc =
  walk fuel (source_read snapshot) root prelude todo seen acc.
Proof.
  induction fuel as [|fuel IH]; intros todo seen acc extra Enough; [lia|].
  cbn [walk Nat.add]. destruct todo as [|path todo]; [reflexivity|].
  destruct (existsb (String.eqb path) seen) eqn:Seen.
  - apply IH. unfold work_potential in *; cbn [List.length] in *; lia.
  - destruct (source_read snapshot path) as [text|] eqn:Read; [|reflexivity].
    destruct (Parse.parse_moss text) as [ast|message] eqn:Parsed; [|reflexivity].
    apply IH.
    pose proof (fresh_step_decreases snapshot root prelude path ast text todo seen Seen Read Parsed).
    unfold next_todo in H. lia.
Qed.
End Bounds.

Definition load_paths (fuel : nat) (read : string -> option string)
    (root prelude entry : string) : Sx.res I.bundle :=
  Sx.rbind (walk fuel read root prelude (L.roots prelude entry) [] [])
    (fun modules => match L.prepare prelude entry modules with
      | inl b => Sx.Good b | inr msg => Sx.Bad ("bundle: " ++ msg) end).

Definition load_from_at (fuel : nat) (read : string -> option string)
    (root prelude entry : string) : Sx.res I.bundle :=
  load_paths fuel read root (L.prelude_path root prelude) (L.normalize root None entry).

Definition load_from := load_from_at 100000.

Definition load_at (fuel : nat) (snapshot : source) (prelude entry : file_path) : Sx.res I.bundle :=
  load_paths fuel (source_read snapshot) "/" (path_text prelude) (path_text entry).

Definition load (snapshot : source) (prelude entry : file_path) : Sx.res I.bundle :=
  load_at (snapshot_fuel snapshot) snapshot prelude entry.

Lemma path_normalized : forall path,
  L.normalize "/" None (path_text path) = path_text path.
Proof.
  intro path. pose proof (path_canonical path) as Valid.
  apply andb_true_iff in Valid as [_ Equal]. apply String.eqb_eq in Equal. exact Equal.
Qed.

Lemma prelude_normalized : forall p, L.prelude_path "/" (path_text p) = path_text p.
Proof.
  intro p. unfold L.prelude_path. destruct (String.eqb (path_text p) "") eqn:E.
  - now apply String.eqb_eq in E.
  - apply path_normalized.
Qed.

Theorem load_from_at_sound : forall fuel read root prelude entry bundle,
  load_from_at fuel read root prelude entry = Sx.Good bundle ->
  L.Bundled read root prelude entry bundle.
Proof.
  intros. unfold load_from_at, load_paths in H. unfold L.Bundled.
  destruct (walk _ _ _ _ _ _ _) as [ms|] eqn:Run in H; [|discriminate].
  exists ms. split; [eapply walk_sound; exact Run|].
  cbn [Sx.rbind] in H. destruct (L.prepare _ _ _) eqn:Ready in H; [|discriminate].
  now injection H as <-.
Qed.

Theorem load_from_sound : forall read root prelude entry bundle,
  load_from read root prelude entry = Sx.Good bundle ->
  L.Bundled read root prelude entry bundle.
Proof. exact (load_from_at_sound 100000). Qed.

Local Lemma snapshot_rows_from_modules : forall read modules,
  (forall m, In m modules ->
    exists text, read (I.am_path m) = Some text /\ canonical_path (I.am_path m) = true) ->
  exists files : list (file_path * string),
    map (fun file => path_text (fst file)) files = map I.am_path modules /\
    forall m text, In m modules -> read (I.am_path m) = Some text ->
      exists path, In (path, text) files /\ path_text path = I.am_path m.
Proof.
  intros read modules. induction modules as [|m modules IH]; intro Read.
  - exists []. split; [reflexivity|intros n text []].
  - destruct (Read m (or_introl eq_refl)) as [text [Head Canonical]].
    destruct (IH ltac:(intros n Member; apply Read; now right)) as [files [Paths Included]].
    exists ((AbsolutePath (I.am_path m) Canonical, text) :: files).
    split.
    + cbn. now rewrite Paths.
    + intros n contents [<-|Member] Found.
      * rewrite Head in Found. injection Found as <-.
        exists (AbsolutePath (I.am_path m) Canonical). split; [now left|reflexivity].
      * destruct (Included n contents Member Found) as [path [Row Path]].
        exists path. split; [now right|exact Path].
Qed.

Lemma collect_contains : forall read todo seen acc raw,
  L.Collect read todo seen acc raw -> incl acc raw.
Proof.
  intros read todo seen acc raw C. induction C.
  - intros m Member. now rewrite <- in_rev.
  - exact IHC.
  - intros m Member. apply IHC. now right.
Qed.

Lemma collect_paths : forall read todo seen acc raw,
  L.Collect read todo seen acc raw ->
  map I.am_path acc = seen -> NoDup seen ->
  (forall p, In p seen -> exists t, read p = Some t) ->
  NoDup (map I.am_path raw) /\ (forall p, In p (map I.am_path raw) -> exists t, read p = Some t).
Proof.
  intros read todo seen acc raw C. induction C; intros Paths Distinct Reads.
  - rewrite map_rev, Paths. split; [now apply NoDup_rev|].
    intros p Member. apply Reads. now rewrite <- in_rev in Member.
  - now apply IHC.
  - apply IHC.
    + cbn. now rewrite Paths.
    + constructor; [|assumption]. intro Member. rewrite <- not_true_iff_false in H. apply H.
      apply existsb_exists. exists p. split; [assumption|apply String.eqb_refl].
    + intros q [<-|Member]; eauto.
Qed.

Lemma collect_transport : forall read todo seen acc raw,
  L.Collect read todo seen acc raw -> forall other,
  (forall p t, In p (map I.am_path raw) -> read p = Some t -> other p = Some t) ->
  L.Collect other todo seen acc raw.
Proof.
  intros read todo seen acc raw C. induction C; intros other Agree.
  - constructor.
  - apply L.Seen; auto.
  - eapply L.Fresh with (text := text) (f := f); auto.
    apply Agree; [|assumption]. apply in_map_iff. exists (I.AModule p false [] f).
    split; [reflexivity|]. apply (collect_contains _ _ _ _ _ C). now left.
Qed.

Lemma prepare_paths : forall p e raw b,
  L.prepare p e raw = inl b -> map I.am_path (I.b_mods b) = map I.am_path raw.
Proof.
  intros p e raw b Ready. unfold L.prepare in Ready.
  destruct (if String.eqb p "" then inl [] else L.visit (List.length raw) raw "" p [])
    as [ms|] eqn:Lib; rewrite ?Lib in Ready; [|discriminate].
  destruct (L.visit _ _ _ _ _) in Ready; [|discriminate].
  injection Ready as <-. cbn [L.finish I.b_mods]. rewrite map_map. apply map_ext.
  intro m. destruct (L.at_path _ _) as [[a env]|]; reflexivity.
Qed.

Theorem load_from_snapshot_witness : forall read root prelude_in entry_in b prelude entry,
  load_from read root prelude_in entry_in = Sx.Good b ->
  L.prelude_path root prelude_in = path_text prelude ->
  L.normalize root None entry_in = path_text entry ->
  (forall m, In m (I.b_mods b) -> canonical_path (I.am_path m) = true) ->
  (forall m text, In m (I.b_mods b) -> read (I.am_path m) = Some text ->
    Syntax.string_utf8_valid text = true) ->
  exists snapshot, L.Bundled (source_read snapshot) "/" (path_text prelude) (path_text entry) b.
Proof.
  intros read root prelude_in entry_in b prelude entry Loaded Prelude Entry Canonical Utf8.
  pose proof (load_from_sound _ _ _ _ _ Loaded) as Bundle.
  unfold L.Bundled in Bundle. rewrite Prelude, Entry in Bundle.
  destruct Bundle as [raw [C Ready]].
  destruct (collect_paths _ _ _ _ _ C eq_refl (NoDup_nil _) ltac:(intros p [])) as [Distinct Reads].
  pose proof (prepare_paths _ _ _ _ Ready) as Names. rewrite <- Names in Distinct, Reads.
  destruct (snapshot_rows_from_modules read (I.b_mods b)) as (files & Paths & Included).
  { intros m Member. destruct (Reads (I.am_path m) (in_map _ _ _ Member)) as [t Read].
    exists t. split; [exact Read|now apply Canonical]. }
  assert (Unique : NoDup (map (fun file => path_text (fst file)) files)) by now rewrite Paths.
  exists (Source files Unique). unfold L.Bundled. rewrite prelude_normalized, path_normalized.
  exists raw. split; [|exact Ready]. eapply collect_transport; [exact C|].
  rewrite <- Names. intros p text Member Read. apply in_map_iff in Member as [m [<- Member]].
  apply source_read_iff. destruct (Included m text Member Read) as [path [Row Path]].
  exists path. repeat split; try assumption. exact (Utf8 m text Member Read).
Qed.

Theorem load_at_sound : forall fuel snapshot prelude entry bundle,
  load_at fuel snapshot prelude entry = Sx.Good bundle ->
  L.Bundled (source_read snapshot) "/" (path_text prelude) (path_text entry) bundle.
Proof.
  intros fuel snapshot prelude entry bundle Run. apply load_from_at_sound with (fuel := fuel).
  unfold load_from_at. rewrite prelude_normalized, path_normalized. exact Run.
Qed.

Theorem load_sound : forall snapshot prelude entry bundle,
  load snapshot prelude entry = Sx.Good bundle ->
  L.Bundled (source_read snapshot) "/" (path_text prelude) (path_text entry) bundle.
Proof. intros; eapply load_at_sound; eassumption. Qed.

Lemma collect_complete : forall snapshot outer todo seen acc ms,
  L.Collect (source_read snapshot) todo seen acc ms -> forall fuel,
  work_potential snapshot todo seen < fuel ->
  walk fuel (source_read snapshot) "/" outer todo seen acc = Sx.Good ms.
Proof.
  intros snapshot outer todo seen acc ms C. induction C; intros [|fuel] Enough; try lia; cbn [walk].
  - reflexivity.
  - rewrite H. apply IHC. unfold work_potential in *. cbn [List.length] in *. lia.
  - pose proof (FrontEndComplete.parse_moss_complete _ _ H1) as Parsed.
    rewrite H, H0, Parsed. apply IHC.
    pose proof (fresh_step_decreases snapshot "/" "" p f text todo seen H H0 Parsed).
    unfold next_todo in H2. lia.
Qed.

Theorem load_complete : forall snapshot prelude entry witness,
  L.Bundled (source_read snapshot) "/" (path_text prelude) (path_text entry) witness ->
  exists bundle, load snapshot prelude entry = Sx.Good bundle.
Proof.
  intros snapshot prelude entry witness Bundle. unfold L.Bundled in Bundle.
  rewrite prelude_normalized, path_normalized in Bundle. destruct Bundle as [raw [C Ready]].
  exists witness. unfold load, load_at, load_paths.
  rewrite (collect_complete _ _ _ _ _ _ C).
  - cbn [Sx.rbind]. now rewrite Ready.
  - unfold snapshot_fuel, work_potential, snapshot_paths.
    rewrite unseen_count_nil, map_length. unfold L.roots.
    destruct (String.eqb (path_text prelude) ""); cbn [List.length]; lia.
Qed.
