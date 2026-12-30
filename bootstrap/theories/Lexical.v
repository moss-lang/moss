(* Resolve nested uses and local variables to private bindings. The output of this
   pass contains only ordinary declarations and executable statements. *)
From Stdlib Require Import List Bool String.
From NM Require Import Surface.
Import ListNotations Surface.Input.
Local Open Scope string_scope.

(* A bind RHS is a value expression only for a val target. Keep that
   distinction across module re-exports, without reading any types. *)
Inductive entry := ModulePath (path : string) | ValueDecl | OtherDecl.
Definition names := list ((bool * name) * entry).
Definition aliases := list ((bool * name) * name).
Record scope := Scope { visible : names; keys : aliases; variables : list (name * name) }.
Record state := State { next : nat; picks : list (string * scope_op) }.
Definition M A := state -> (A * state + string)%type.
Definition pure {A} (x : A) : M A := fun s => inl (x,s).
Definition fail {A} (msg : string) : M A := fun _ => inr msg.
Definition bind {A B} (a : M A) (f : A -> M B) : M B :=
  fun s => match a s with inl (x,t) => f x t | inr msg => inr msg end.
Local Notation "'let!' x ':=' v 'in' e" :=
  (bind v (fun x => e)) (at level 200, x pattern, v at level 100, e at level 200).
Definition fresh : M nat := fun s => inl (next s, State (S (next s)) (picks s)).
Fixpoint each {A B} (f : A -> M B) (xs : list A) : M (list B) :=
  match xs with
  | [] => pure []
  | x :: rest => let! y := f x in let! ys := each f rest in pure (y :: ys)
  end.
Definition optional {A B} (f : A -> M B) (x : option A) : M (option B) :=
  match x with None => pure None | Some a => let! b := f a in pure (Some b) end.

Definition lookup {A} (xs : list ((bool * name) * A)) (dot : bool) (x : name) :=
  find (fun '((d,y),_) => Bool.eqb d dot && String.eqb x y) xs.
Definition rename (r : scope) (dot : bool) (x : name) :=
  match lookup (keys r) dot x with Some (_,y) => y | None => x end.
(* Only detached lookup is lexical. Receiver-keyed lookup always uses
   the written label, including when a detached name shadows an outer one. *)
Definition label (x : name) :=
  if String.prefix "%use" x then
    match String.index 0 "_" x with
    | Some i => String.substring (S i) (String.length x) x
    | None => x
    end
  else x.
Definition qualify (r : scope) (p : path) :=
  match p with [] => [] | x :: xs => rename r false x :: xs end.
Definition method (r : scope) (p : path) :=
  match p with [x] => [rename r true x] | _ => qualify r p end.
(* One fresh index per simultaneous binding group. Equal spellings in a
   group must remain equal for duplicate parameter and pattern checks. *)
Definition local_key (i : nat) (x : name) := "%local" ++ Syntax.nat_digits (S i) i "" ++ "_" ++ x.
(* The loader resolves source binders before typing. Bracket-call
   expansion introduces its own private argument temporaries afterwards.
   Neither kind of reference falls back to lookup in the module. *)
Definition local_name (n : name) : bool :=
  String.prefix "%local" n || String.prefix "%arg" n.
Definition local_path (p : path) : bool :=
  match p with [n] => local_name n | _ => false end.

Definition locals (r : scope) (i : nat) (xs : list name) :=
  Scope (visible r) (keys r) (app (map (fun x => (x,local_key i x)) xs) (variables r)).
Definition value (r : scope) (p : path) :=
  match p with
  | [x] => match find (fun q => String.eqb (fst q) x) (variables r) with
           | Some (_,y) => [y] | None => qualify r p end
  | _ => qualify r p
  end.

Section Resolve.
Variable exports : string -> names.
Fixpoint follow (env : names) (p : path) : option string :=
  match p with
  | [] => None
  | x :: xs =>
      match lookup env false x with
      | Some (_,ModulePath m) => match xs with [] => Some m | _ => follow (exports m) xs end
      | _ => None
      end
  end.

(* One key per namespace and spelling in a region. Repeated selections
   thus undergo exactly the same collision check as module-level uses. *)
Definition pick (i : nat) (m : string) (r : scope) (dot : bool) (x y : name)
    (target : entry) : M scope :=
  let key := "%use" ++ Syntax.show_nat i ++ "_" ++ y in
  let op := LocalPick (AUse dot x (Some (dot,key))) in
  fun s => inl (Scope (((dot,y),target) :: visible r) (((dot,y),key) :: keys r) (variables r),
                 State (next s) ((m,op) :: picks s)).
Definition open_use (i : nat) (r : scope) (d : directive) : M scope :=
  match d with
  | ImportFile _ _ => fail "file import in local scope"
  | UseFrom p item =>
    match follow (visible r) p with
    | None => fail ("expected a module in use: " ++ String.concat "::" p)
    | Some m =>
      match item with
      | Some u =>
        match lookup (exports m) (u_dot u) (u_name u) with
        | None => fail (String.concat "::" p ++ " does not export " ++ u_name u)
        | Some (_,target) =>
            let y := match u_alias u with None => u_name u | Some (_,y) => y end in
            pick i m r (u_dot u) (u_name u) y target
        end
      | None => fold_left (fun acc '((d,x),v) =>
            let! r' := acc in pick i m r' d x x v) (exports m) (pure r)
      end
    end
  end.

Fixpoint spec_in (r : scope) (s : spec) : spec :=
  match s with Spec p d a =>
    Spec (option_map (qualify r) p) (option_map (rename r true) d)
      (option_map (map (fun b => (qualify r (fst b), spec_in r (snd b)))) a)
  end.
Definition app_in r (a : sapp) :=
  option_map (map (fun b => (qualify r (fst b),spec_in r (snd b)))) a.
Fixpoint ty_in (r : scope) (t : aty) : aty :=
  match t with
  | ATRef p a => ATRef (qualify r p) (app_in r a)
  | ATUnion ts => ATUnion (map (ty_in r) ts)
  | ATRec fs => ATRec (map (fun f => (fst f, ty_in r (snd f))) fs)
  | _ => t
  end.
Definition assume_in r a :=
  match a with
  | AIHead (p,d) => AIHead (qualify r p, option_map (rename r true) d)
  | AIEq l t => AIEq (ty_in r l) (ty_in r t)
  end.
Definition context_in r a :=
  match a with
  | CISpec s => CISpec (spec_in r s)
  | CIEq l t => CIEq (ty_in r l) (ty_in r t)
  end.
(* Keep field labels and tag heads intact. A pun always binds its label,
   whereas an explicit name in a pattern can already designate a tag. *)
Definition binder (r : scope) (x : name) :=
  match lookup (visible r) false x with None => true | _ => false end.
Fixpoint pat_in (r : scope) (i : nat) (p : apat) : apat :=
  match p with
  | APWild => APWild
  | APPath [x] => APPath [if binder r x then local_key i x else rename r false x]
  | APPath q => APPath (qualify r q)
  | APTag q a n => APTag (qualify r q) (pat_in r i a) n
  | APRec q fs => APRec (option_map (qualify r) q)
      (map (fun '(x,a) => (x,Some (match a with None => APPath [local_key i x]
                                    | Some b => pat_in r i b end))) fs)
  end.
Fixpoint bound (r : scope) (p : apat) : list name :=
  match p with
  | APPath [x] => if binder r x then [x] else []
  | APTag _ a _ => bound r a
  | APRec _ fs => flat_map (fun '(x,a) => match a with None => [x] | Some b => bound r b end) fs
  | _ => []
  end.
Fixpoint is_value (env : names) (p : path) :=
  match p with
  | [] => false
  | x :: xs => match lookup env false x with
      | Some (_,ValueDecl) => match xs with [] => true | _ => false end
      | Some (_,ModulePath m) => is_value (exports m) xs
      | _ => false
      end
  end.
Definition binding (f : aexpr -> M aexpr) r (b : spec * option aexpr) :=
  let read := match fst b with
              | Spec (Some p) None _ => is_value (visible r) p
              | _ => false end in
  let! e := match read, snd b with
    | false, Some (AEPath p a) => pure (Some (AEPath (qualify r p) (app_in r a)))
    | false, Some (AEField (AEPath p None) x bare) =>
        pure (Some (AEField (AEPath (qualify r p) None) x bare))
    | _, _ => optional f (snd b) end in
  pure (spec_in r (fst b),e).
Definition field (f : aexpr -> M aexpr) r (b : name * option aexpr) :=
  let! e := optional f (snd b) in
  let x := fst b in
  match e, value r [x] with
  | None, [y] => pure (x,if String.eqb x y then None else Some (AEPath [y] None))
  | _,_ => pure (x,e)
  end.

Fixpoint expression (r : scope) (e : aexpr) {struct e} : M aexpr :=
  match e with
  | AEPath p a => pure (AEPath (value r p) (app_in r a))
  | AECall p bs es =>
      let! bs' := optional (each (binding (expression r) r)) bs in
      let! es' := each (expression r) es in pure (AECall (qualify r p) bs' es')
  | AEField y x bare => let! y' := expression r y in pure (AEField y' x bare)
  | AEMeth y p es =>
      let! y' := expression r y in let! es' := each (expression r) es in pure (AEMeth y' (method r p) es')
  | AERec p a fs => let! fs' := each (field (expression r) r) fs in pure (AERec (qualify r p) (app_in r a) fs')
  | AEBareRecord fs => let! fs' := each (field (expression r) r) fs in pure (AEBareRecord fs')
  | AEIf y b z =>
      let! y' := expression r y in let! b' := block r b in let! z' := optional (expression r) z in
      pure (AEIf y' b' z')
  | AEMatch y arms =>
      let! y' := expression r y in
      let! arms' := each (fun a =>
        let! i := fresh in
        let! e' := expression (locals r i (bound r (fst a))) (snd a) in
        pure (pat_in r i (fst a),e')) arms in
      pure (AEMatch y' arms')
  | AEReturn x => let! x' := optional (expression r) x in pure (AEReturn x')
  | AEBlock b => let! b' := block r b in pure (AEBlock b')
  | AEUnary op x => let! x' := expression r x in pure (AEUnary op x')
  | AEBinary op x y => let! x' := expression r x in let! y' := expression r y in pure (AEBinary op x' y')
  | AELam ps ret body =>
      let! i := fresh in
      let! body' := expression (locals r i (map fst ps)) body in
      pure (AELam (map (fun p => (local_key i (fst p), option_map (ty_in r) (snd p))) ps) (option_map (ty_in r) ret) body')
  | _ => pure e
  end
with block (r : scope) (b : ablock) {struct b} : M ablock :=
  match b with ABlock ss tail =>
    let! i := fresh in
    let fix walk (env : scope) (xs : list astmt) {struct xs} : M ablock :=
      match xs with
      | [] => let! t := optional (expression env) tail in pure (ABlock [] t)
      | ASUse u :: rest => let! env' := open_use i env u in walk env' rest
      | s :: rest =>
          let! s' := statement env s in
          (* The initializer sees the previous binding. *)
          let! row := match s' with
            | ASLet x t y => let! j := fresh in pure (ASLet (local_key j x) t y,locals env j [x])
            | ASVar x t y => let! j := fresh in pure (ASVar (local_key j x) t y,locals env j [x])
            | _ => pure (s',env) end in
          let! b' := walk (snd row) rest in
          let 'ABlock ys t := b' in pure (ABlock (fst row :: ys) t)
      end in walk r ss
  end
with statement (r : scope) (s : astmt) {struct s} : M astmt :=
  match s with
  | ASLet x t y => let! y' := expression r y in pure (ASLet x (option_map (ty_in r) t) y')
  | ASVar x t y => let! y' := expression r y in pure (ASVar x (option_map (ty_in r) t) y')
  | ASAssign x y => let! y' := expression r y in pure (ASAssign (hd x (value r [x])) y')
  | ASBind bs => let! bs' := each (binding (expression r) r) bs in pure (ASBind bs')
  | ASWhile y b => let! y' := expression r y in let! b' := block r b in pure (ASWhile y' b')
  | ASLoop b => let! b' := block r b in pure (ASLoop b')
  | ASExpr e => let! e' := expression r e in pure (ASExpr e')
  | ASUse _ => fail "unexpected use"
  end.

Fixpoint declaration (r : scope) (d : adecl) {struct d} : M adecl :=
  match d with
  | ADAssume items ds =>
      let! i := fresh in
      let fix walk (env : scope) (xs : list adecl) {struct xs} : M (list adecl) :=
        match xs with
        | [] => pure []
        | ADUse u :: rest => let! env' := open_use i env u in walk env' rest
        | x :: rest => let! y := declaration env x in let! ys := walk env rest in pure (y :: ys)
        end in
      let! ds' := walk r ds in pure (ADAssume (map (assume_in r) items) ds')
  | ADAlias n t => pure (ADAlias n (ty_in r t))
  | ADTag n ps a t => pure (ADTag n (map (rename r false) ps) a (ty_in r t))
  | ADVal n t v => let! v' := optional (expression r) v in pure (ADVal n (ty_in r t) v')
  | ADFn recv n ps ret b =>
      let! i := fresh in
      let! b' := optional (block (locals r i (map fst ps))) b in
      pure (ADFn recv n (map (fun p => (local_key i (fst p),ty_in r (snd p))) ps) (option_map (ty_in r) ret) b')
  | ADCtx n items => pure (ADCtx n (map (context_in r) items))
  | ADFunctor n ps args res body =>
      let! body' := optional (each (each (binding (expression r) r))) body in
      pure (ADFunctor n (option_map (map (rename r false)) ps) (map (spec_in r) args) (map (spec_in r) res) body')
  | ADScopedFunctor n args res ss =>
      let! b := block r (ABlock ss None) in
      let 'ABlock bs _ := b in
      pure (parsed_functor n None (map (spec_in r) args) (map (spec_in r) res) (Some bs))
  | ADUse _ => fail "unexpected module use"
  | _ => pure d
  end.
Definition normalize (env : names) (ds : list adecl) :=
  each (declaration (Scope env [] [])) ds (State 0 []).
End Resolve.
