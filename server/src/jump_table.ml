(* This file is part of the Catala compiler, a specification language for tax
   and social benefits computation rules. Copyright (C) 2024 Inria, contributor:
   Vincent Botbol <vincent.botbol@inria.fr>

   Licensed under the Apache License, Version 2.0 (the "License"); you may not
   use this file except in compliance with the License. You may obtain a copy of
   the License at

   http://www.apache.org/licenses/LICENSE-2.0

   Unless required by applicable law or agreed to in writing, software
   distributed under the License is distributed on an "AS IS" BASIS, WITHOUT
   WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied. See the
   License for the specific language governing permissions and limitations under
   the License. *)

open Catala_utils
open Shared_ast
open Utils
open Scopelang.Ast

let hash_info (type a) (module M : Uid.Id with type t = a) (v : a) : int =
  Hashtbl.hash (M.get_info v)

module LTable = Stdlib.Map.Make (Int)

type lookup_entry = {
  declaration : Pos.t option;
  definitions : Pos.t list option;
  usages : Pos.t list option;
  types : Pos.t list option;
}

let pp_lookup_entry fmt { declaration; definitions; usages; types } =
  let open Format in
  let pp_pos fmt p = pp_print_string fmt @@ Pos.to_string_short p in
  fprintf fmt
    "declaration: %a@\n\
     @[<v 2>definitions:@ %a@]@\n\
     @[<v 2>usages:@ %a@]@\n\
     @[<v 2>types:@ %a@]"
    (pp_opt pp_pos) declaration
    (pp_opt (pp_print_list ~pp_sep:pp_print_cut pp_pos))
    definitions
    (pp_opt (pp_print_list ~pp_sep:pp_print_cut pp_pos))
    usages
    (pp_opt (pp_print_list ~pp_sep:pp_print_cut pp_pos))
    types

let pp_gname
    (type a b)
    ~name
    (module M : Uid.Id with type t = a and type info = b * Pos.t)
    fmt
    (v : a) : unit =
  Format.fprintf fmt "%s: (%s) at %s" (M.to_string v)
    (M.get_info v |> snd |> Pos.to_string_short)
    name

let pp_qname
    (type a)
    ~name
    (module M : Uid.Qualified with type t = a)
    fmt
    (v : a) : unit =
  Format.fprintf fmt "%s (%s) at %s" (M.to_string v)
    (M.get_info v |> snd |> Pos.to_string_short)
    name

let empty_lookup =
  { declaration = None; definitions = None; usages = None; types = None }

type jump = { hash : int; name : string; typ : typ; id : int option }

type sjump = {
  hash : int;
  name : string;
  scope_decl : typed Scopelang.Ast.scope_decl;
}

type mjump = {
  hash : int;
  name : string;
  alias : string option;
  mcontent : Surface.Ast.module_content;
}

type var =
  | Topdef of jump
  | Definition of jump
  | Declaration of jump
  | Usage of jump
  | Type of jump
  | Literal of typ
  | Scope_decl of sjump
  | Scope_use of sjump
  | Scope_def of sjump
  | Module_def of mjump
  | Module_use of mjump
  | Module_decl of mjump

let pp_module_jump fmt { mcontent; alias; hash; _ } =
  let open Format in
  fprintf fmt "%s#%d %a"
    (Mark.remove mcontent.module_modname.module_name)
    hash
    (pp_opt (fun fmt alias -> fprintf fmt "(alias:%s)" alias))
    alias

let make_mjump
    ?alias
    (mname : ModuleName.t)
    (mcontent : Surface.Ast.module_content) =
  let hash = Hashtbl.hash (Mark.get mcontent.module_modname.module_name) in
  { hash; name = ModuleName.to_string mname; alias; mcontent }

let pp_var ppf =
  let open Format in
  function
  | Topdef { name; hash; _ } -> fprintf ppf "topdef: %s#%d" name hash
  | Definition { name; hash; _ } -> fprintf ppf "definition: %s#%d" name hash
  | Declaration { name; hash; _ } -> fprintf ppf "declaration: %s#%d" name hash
  | Usage { name; hash; _ } -> fprintf ppf "usage: %s#%d" name hash
  | Type { name; hash; _ } -> fprintf ppf "type: %s#%d" name hash
  | Literal typ -> fprintf ppf "literal: %a" Print.typ typ
  | Scope_use { name; hash; _ } -> fprintf ppf "scope_use: %s#%d" name hash
  | Scope_decl { name; hash; _ } -> fprintf ppf "scope_decl: %s#%d" name hash
  | Scope_def { name; hash; _ } -> fprintf ppf "scope_def: %s#%d" name hash
  | Module_use mjump -> fprintf ppf "mod_usage: %a" pp_module_jump mjump
  | Module_decl mjump -> fprintf ppf "mod_decl: %a" pp_module_jump mjump
  | Module_def mjump -> fprintf ppf "mod_def: %a" pp_module_jump mjump

module PMap = Position_map.Make (struct
  type t = var

  let compare = compare
  let format = pp_var
end)

type traversal_ctxt = {
  ctx : Desugared.Name_resolution.context;
  scope_structs : ScopeName.t StructName.Map.t;
  module_lookup : ModuleName.t -> mjump;
  scope_lookup : sjump ScopeName.Map.t;
}

type t = { pos_map : PMap.pmap; lookup_table : lookup_entry LTable.t }

let pp_table ppf { declaration; definitions; usages; types } =
  let open Format in
  fprintf ppf "decl: %a, def: %a, usage: %a, types: %a"
    (pp_print_option
       ~none:(fun fmt () -> fprintf fmt "none")
       (fun fmt _ -> fprintf fmt "some"))
    declaration
    (pp_print_option
       ~none:(fun fmt () -> fprintf fmt "none")
       (fun fmt _ -> fprintf fmt "some"))
    definitions
    (pp_print_option
       ~none:(fun fmt () -> fprintf fmt "none")
       (fun fmt _ -> fprintf fmt "some"))
    usages
    (pp_print_option
       ~none:(fun fmt () -> fprintf fmt "none")
       (fun fmt _ -> fprintf fmt "some"))
    types

let find key proj bindings =
  List.find_opt (fun (k, _) -> proj key = proj k) bindings

let populate_struct_def (tctx : traversal_ctxt) name fields m k =
  let m =
    (* Populate struct's path components *)
    List.fold_left
      (fun acc mname ->
        let mjump = tctx.module_lookup mname in
        let pos = Mark.get (ModuleName.get_info mname) in
        PMap.add pos (Module_use mjump) acc)
      m (StructName.path name)
  in
  match
    find name StructName.to_string (StructName.Map.bindings tctx.ctx.structs)
  with
  | None ->
    (* Structure not found: should not happen *)
    Log.warn (fun m ->
        m "struct %a not found in context" StructName.format name);
    m
  | Some (struct_decl, (struct_typ, _)) ->
    (* Add a reference for the structure *)
    let struct_pos = StructName.get_info name |> Mark.get in
    let m =
      let name = StructName.to_string name in
      let hash = Hashtbl.hash (StructName.get_info struct_decl) in
      let typ =
        let pos_decl = Mark.get (StructName.get_info struct_decl) in
        Mark.add pos_decl (TStruct struct_decl)
      in
      let jump = { hash; name; typ; id = None } in
      PMap.add_all struct_pos [Usage jump; Type jump] m
    in
    (* Add a reference for all fields *)
    StructField.Map.fold
      (fun sfield e m ->
        match
          find sfield StructField.to_string
            (StructField.Map.bindings struct_typ)
        with
        | None ->
          Log.warn (fun m ->
              m "struct %a not found in context" StructName.format name);
          k e m
        | Some (decl_field, typ) ->
          let name = StructField.to_string sfield in
          let _, pos = StructField.get_info sfield in
          let hash = hash_info (module StructField) decl_field in
          let var = Definition { name; hash; typ; id = None } in
          let m = PMap.add pos var m in
          k e m)
      fields m

let populate_enum_inject
    (tctx : traversal_ctxt)
    (enum_name : EnumName.t)
    (cons : EnumConstructor.t)
    m =
  let m =
    (* Populate enum's path components *)
    List.fold_left
      (fun acc mname ->
        let mjump = tctx.module_lookup mname in
        let pos = Mark.get (ModuleName.get_info mname) in
        PMap.add pos (Module_use mjump) acc)
      m (EnumName.path enum_name)
  in
  let enum_decl_opt =
    find enum_name EnumName.to_string (EnumName.Map.bindings tctx.ctx.enums)
  in
  match enum_decl_opt with
  | None -> m
  | Some (enum_decl, (enum_decl_typ, _vis)) -> (
    let typ =
      let pos_decl = Mark.get (EnumName.get_info enum_decl) in
      Mark.add pos_decl (TEnum enum_decl)
    in
    (* Add enum reference *)
    let m =
      let name = EnumName.to_string enum_name in
      let pos = Mark.get (EnumName.get_info enum_name) in
      let hash = Hashtbl.hash (EnumName.get_info enum_decl) in
      let jump = { name; hash; typ; id = None } in
      PMap.(add pos (Usage jump) m |> add pos (Type jump))
    in
    (* Add enum's constructor reference *)
    find cons EnumConstructor.to_string
      (EnumConstructor.Map.bindings enum_decl_typ)
    |> function
    | None -> m
    | Some (enum_constr_decl, _typ) ->
      let name = EnumConstructor.to_string cons in
      let hash = hash_info (module EnumConstructor) enum_constr_decl in
      let var = Usage { name; hash; typ; id = None } in
      let pos = Mark.get (EnumConstructor.get_info cons) in
      PMap.add pos var m)

let populate_scopecall (tctx : traversal_ctxt) pos scope args acc f =
  let acc =
    (* Populate scope's path components *)
    List.fold_left
      (fun acc mname ->
        let mjump = tctx.module_lookup mname in
        let pos = Mark.get (ModuleName.get_info mname) in
        PMap.add pos (Module_use mjump) acc)
      acc (ScopeName.path scope)
  in
  let sjump = ScopeName.Map.find scope tctx.scope_lookup in
  let acc = PMap.add pos (Scope_use sjump) acc in
  ScopeVar.Map.fold
    (fun scope_var (def_pos, e) acc ->
      let name = ScopeVar.to_string scope_var in
      let name =
        String.split_on_char '#' name |> function [] -> name | h :: _ -> h
      in
      let typ =
        match
          ScopeVar.Map.to_seq tctx.ctx.var_typs
          |> Seq.find (fun (sv', _) -> ScopeVar.to_string sv' = name)
        with
        | None ->
          Message.warning "no type found for %s (%s)" name
            (Pos.to_string_shorter pos);
          TLit TUnit, Pos.void
        | Some (_, t) -> t.Desugared.Name_resolution.var_sig_typ
      in
      let hash = hash_info (module ScopeVar) scope_var in
      let var = Definition { name; hash; typ; id = None } in
      let acc = PMap.add def_pos var acc in
      f scope_var e acc)
    args acc

let rec traverse_typ (tctx : traversal_ctxt) ((typ, pos) : naked_typ * Pos.t) m
    : PMap.acc =
  match typ with
  | TStruct struct_name -> begin
    StructName.Map.find_opt struct_name tctx.scope_structs
    |> function
    | None ->
      let m =
        (* Populate struct's path components *)
        List.fold_left
          (fun acc mname ->
            let mjump = tctx.module_lookup mname in
            let pos = Mark.get (ModuleName.get_info mname) in
            PMap.add pos (Module_use mjump) acc)
          m
          (StructName.path struct_name)
      in
      let name = StructName.to_string struct_name in
      let hash = Hashtbl.hash (StructName.get_info struct_name) in
      let jump = { name; hash; typ = typ, pos; id = None } in
      let m = PMap.add pos (Type jump) m in
      PMap.add pos (Usage jump) m
    | Some scope_name -> begin
      (* If a scope's out struct is referenced, populate with the scope's
         signature instead. *)
      ScopeName.Map.find_opt scope_name tctx.scope_lookup
      |> function
      | None -> (* shouldn't happen *) m
      | Some sjump -> PMap.add pos (Scope_use sjump) m
      end
    end
  | TEnum enum_name ->
    let m =
      (* Populate enum's path components *)
      List.fold_left
        (fun acc mname ->
          let mjump = tctx.module_lookup mname in
          let pos = Mark.get (ModuleName.get_info mname) in
          PMap.add pos (Module_use mjump) acc)
        m (EnumName.path enum_name)
    in
    let name = EnumName.to_string enum_name in
    let hash = Hashtbl.hash (EnumName.get_info enum_name) in
    let jump = { name; hash; typ = typ, pos; id = None } in
    let m = PMap.add pos (Type jump) m in
    PMap.add pos (Usage jump) m
  | TArrow (tl, t) -> List.fold_right (traverse_typ tctx) (t :: tl) m
  | TTuple tl -> List.fold_right (traverse_typ tctx) tl m
  | TOption typ | TArray typ | TDefault typ -> traverse_typ tctx typ m
  | TLit _lit -> PMap.add pos (Literal (typ, pos)) m
  | TForAll _ | TVar _ | TClosureEnv | TError | TAbstract _ -> m

(* Local variables are keyed on their Bindlib uid, so that a binder and its
   usages match. [id] stays [None]: it is reserved for [ScopeVar.id]s. *)
let local_var_jump (var : _ Bindlib.var) (typ : typ) : jump =
  let name = Bindlib.name_of var in
  let hash = Hashtbl.hash (`Local_var, Bindlib.uid_of var) in
  { name; hash; typ; id = None }

(* [rule_params]: where each rule defining [e] writes its parameters (the [x]
   in [definition v of x]), per variable defined. *)
let traverse_expr
    ?(rule_params = ScopeVar.Map.empty)
    (tctx : traversal_ctxt)
    (e : (scopelang, typed) gexpr)
    m =
  let open Shared_ast in
  let open Catala_utils in
  (* Parameters of a scope variable are keyed on their declaration, so that all
     the definitions of the variable, in any scope, share the same [x]. *)
  let param_keys = Hashtbl.create 7 in
  let local_var_jump var typ =
    let jump = local_var_jump var typ in
    match Hashtbl.find_opt param_keys (Bindlib.uid_of var) with
    | Some hash -> { jump with hash }
    | None -> jump
  in
  let rec f (bnd_ctx : Bindlib.ctxt) (e : (scopelang, typed) gexpr) acc =
    let (Typed { pos; ty = typ }) = Mark.get e in

    match Mark.remove e with
    | EDefault { excepts; just; cons } ->
      let acc =
        match Mark.remove just with
        (* ignore boolean conditions *)
        | ELit (LBool _) -> acc
        | _ -> f bnd_ctx just acc
      in
      let lfold x acc = List.fold_left (fun acc x -> f bnd_ctx x acc) acc x in
      acc |> lfold excepts |> f bnd_ctx cons
    | ELit _l -> PMap.add pos (Literal typ) acc
    | ELocation (ScopelangScopeVar { name }) ->
      let (scope_var : ScopeVar.t), pos = name in
      let name = ScopeVar.to_string scope_var in
      let hash = hash_info (module ScopeVar) scope_var in
      let var = Usage { name; hash; typ; id = None } in
      PMap.add pos var acc
    | ELocation (ToplevelVar { name; _ }) ->
      let (topdef_var : TopdefName.t), _ = name in
      let acc =
        List.fold_left
          (fun acc mname ->
            let mjump = tctx.module_lookup mname in
            let pos = Mark.get (ModuleName.get_info mname) in
            PMap.add pos (Module_use mjump) acc)
          acc
          (TopdefName.path topdef_var)
      in
      let name = TopdefName.to_string topdef_var in
      let hash = Hashtbl.hash (TopdefName.get_info topdef_var) in
      let var = Usage { name; hash; typ; id = None } in
      PMap.add pos var acc
    | EStructAccess { name = _; e = sub_expr; field } ->
      let name = StructField.to_string field in
      let (Typed { pos = _; ty = _ }) = Mark.get sub_expr in
      let hash = hash_info (module StructField) field in
      let var = Usage { name; hash; typ; id = None } in
      let acc = PMap.add pos var acc in
      f bnd_ctx sub_expr acc
    | EStruct { name; fields } ->
      populate_struct_def tctx name fields acc (f bnd_ctx)
    | EInj { name; e; cons } ->
      let acc = populate_enum_inject tctx name cons acc in
      if Mark.remove e = ELit LUnit then
        (* Don't recurse when the next expression is nil *)
        acc
      else f bnd_ctx e acc
    | EAbs { binder; pos; tys } ->
      let xs, body, bnd_ctx = Bindlib.unmbind_in bnd_ctx binder in
      let xs_info =
        List.mapi (fun i (pos, tau) -> xs.(i), pos, tau) (List.combine pos tys)
      in
      let acc =
        List.fold_left
          (fun acc (var, pos, typ) ->
            PMap.add pos (Definition (local_var_jump var typ)) acc)
          acc xs_info
      in
      f bnd_ctx body acc
    | EVar var -> PMap.add pos (Usage (local_var_jump var typ)) acc
    | EMatch { name = _; e; cases } ->
      let acc = f bnd_ctx e acc in
      EnumConstructor.Map.fold
        (fun constr e acc ->
          let name = EnumConstructor.to_string constr in
          let hash = hash_info (module EnumConstructor) constr in
          let var = Usage { name; hash; typ; id = None } in
          PMap.add pos var acc |> f bnd_ctx e)
        cases acc
    | EScopeCall { scope; args } ->
      populate_scopecall tctx pos scope args acc (fun _ -> f bnd_ctx)
    | EApp _ -> Expr.shallow_fold (f bnd_ctx) e acc
    | EEmpty | EIfThenElse _ | EArray _ | EAppOp _ | ETuple _ | ETupleAccess _
    | EFatalError _ | EPureDefault _ | EErrorOnEmpty _ | EPos _ | EAssert _
    | EBad ->
      Expr.shallow_fold (f bnd_ctx) e acc
  in
  (* Traverse the definition [e] of a variable, given its rules' parameter
     positions. *)
  let def rule_params e m =
    match Mark.remove e with
    | EAbs { binder; pos; tys } when not (List.mem Pos.void pos) ->
      (* Each parameter is defined in the declaration ([pos]); the [x] of each
         rule is another occurrence of it. *)
      let xs, body, bnd_ctx = Bindlib.unmbind_in Bindlib.empty_ctxt binder in
      let xs = Array.to_list xs in
      (* Key the parameters on their declaration, before traversing the body. *)
      List.iter2
        (fun x p ->
          Hashtbl.replace param_keys (Bindlib.uid_of x)
            (Hashtbl.hash (`Param, p)))
        xs pos;
      let jumps = List.map2 local_var_jump xs tys in
      let add kind m p j = PMap.add p (kind j) m in
      let m = List.fold_left2 (add (fun j -> Definition j)) m pos jumps in
      let m =
        List.fold_left
          (fun m ps -> List.fold_left2 (add (fun j -> Usage j)) m ps jumps)
          m rule_params
      in
      f bnd_ctx body m
    | _ -> f Bindlib.empty_ctxt e m
  in
  let params v =
    ScopeVar.Map.find_opt v rule_params
    |> Option.fold ~none:[] ~some:RuleName.Map.values
  in
  match Mark.remove e with
  | EScopeCall { scope; args } ->
    (* Sub-scope: each argument defines one input. *)
    let (Typed { pos; _ }) = Mark.get e in
    populate_scopecall tctx pos scope args m (fun v -> def (params v))
  | _ ->
    (* Scope variable: [rule_params] has one entry, for the variable itself. *)
    def
      (List.concat_map RuleName.Map.values (ScopeVar.Map.values rule_params))
      e m

let traverse_scope_def tctx (rule : typed rule) m : PMap.acc =
  match rule with
  | ScopeVarDefinition { var; typ; io = _; e; rule_params } ->
    let var, pos_l = var in
    let name = ScopeVar.to_string var in
    let hash = hash_info (module ScopeVar) var in
    let id = Some (ScopeVar.id var) in
    let var = Definition { name; hash; typ; id } in
    let m = List.fold_right (fun p -> PMap.add p var) pos_l m in
    let m = traverse_typ tctx typ m in
    traverse_expr ~rule_params tctx e m
  | Assertion e -> traverse_expr tctx e.e m

let traverse_scope_sig tctx (scope : _ scope_decl) m : PMap.acc =
  ScopeVar.Map.fold
    (fun scope_var var_ty m ->
      (* FIXME: subscope type definition is buggy *)
      let m = traverse_typ tctx var_ty.svar_out_ty m in
      let name = ScopeVar.to_string scope_var in
      let pos = Mark.get (ScopeVar.get_info scope_var) in
      let hash = hash_info (module ScopeVar) scope_var in
      let var =
        Declaration
          {
            name;
            hash;
            typ = var_ty.svar_out_ty;
            id = Some (ScopeVar.id scope_var);
          }
      in
      PMap.add pos var m)
    scope.scope_sig m

let traverse_scope tctx (scope : typed scope_decl) m : PMap.acc =
  let m = traverse_scope_sig tctx scope m in
  List.fold_right (traverse_scope_def tctx) scope.scope_decl_rules m

let traverse_topdef
    tctx
    (topdef : TopdefName.t)
    ((e, typ, _vis, _meta) : typed expr * typ * visibility * bool)
    m : PMap.acc =
  let name = TopdefName.to_string topdef in
  let topdef_pos = snd (TopdefName.get_info topdef) in
  let hash = Hashtbl.hash (TopdefName.get_info topdef) in
  let topdef = Topdef { name; hash; typ; id = None } in
  let m = PMap.add topdef_pos topdef m in
  let m = traverse_typ tctx typ m in
  traverse_expr tctx e m

let traverse_ctx (tctx : traversal_ctxt) m : PMap.acc =
  let m =
    StructName.Map.fold
      (fun struct_name (fields, _vis) m ->
        let name = StructName.to_string struct_name in
        let pos = Mark.get (StructName.get_info struct_name) in
        let hash = Hashtbl.hash (StructName.get_info struct_name) in
        let m =
          PMap.add pos
            (Declaration
               { name; hash; typ = TStruct struct_name, pos; id = None })
            m
        in
        StructField.Map.fold
          (fun sf typ m ->
            let m = traverse_typ tctx typ m in
            let name = StructField.to_string sf in
            let pos = Mark.get (StructField.get_info sf) in
            let hash = hash_info (module StructField) sf in
            let var = Declaration { name; hash; typ; id = None } in
            PMap.add pos var m)
          fields m)
      tctx.ctx.structs m
  in
  let m =
    EnumName.Map.fold
      (fun enum_name (cstrs, _vis) m ->
        let name = EnumName.to_string enum_name in
        let pos = Mark.get (EnumName.get_info enum_name) in
        let hash = Hashtbl.hash (EnumName.get_info enum_name) in
        let enum_type = TEnum enum_name, pos in
        let m =
          PMap.add pos
            (Declaration { name; hash; typ = enum_type; id = None })
            m
        in
        EnumConstructor.Map.fold
          (fun ecstr typ m ->
            let m = traverse_typ tctx typ m in
            let name = EnumConstructor.to_string ecstr in
            let pos = Mark.get (EnumConstructor.get_info ecstr) in
            let hash = hash_info (module EnumConstructor) ecstr in
            let var = Declaration { name; hash; typ = enum_type; id = None } in
            PMap.add pos var m)
          cstrs m)
      tctx.ctx.enums m
  in
  m

let traverse
    (ctx : Desugared.Name_resolution.context)
    (module_lookup : ModuleName.t -> mjump)
    (prog : _ program)
    (m : PMap.acc) =
  let (all_scopes : typed scope_decl list) =
    ScopeName.Map.values prog.program_scopes |> List.map Mark.remove
  in
  let scope_structs =
    ScopeName.Map.fold
      (fun scope_name scope_context m ->
        StructName.Map.add
          scope_context.Desugared.Name_resolution.scope_out_struct scope_name m)
      ctx.scopes StructName.Map.empty
  in
  let add_scope_lookup (scope_decl : _ scope_decl) map =
    let scope_decl_name = scope_decl.scope_decl_name in
    let ((name, _pos) as info) = ScopeName.get_info scope_decl_name in
    let hash = Hashtbl.hash info in
    let sjump : sjump = { name; hash; scope_decl } in
    ScopeName.Map.add scope_decl_name sjump map
  in
  let scope_lookup : sjump ScopeName.Map.t =
    ModuleName.Map.fold
      (fun _m_name (decl_map : _ ScopeName.Map.t) scope_lookup_map ->
        ScopeName.Map.fold
          (fun _sname (scope : (_ scope_decl, _) Mark.ed)
               (scope_lookup_map : sjump ScopeName.Map.t) ->
            let scope = Mark.remove scope in
            add_scope_lookup scope scope_lookup_map)
          decl_map scope_lookup_map)
      prog.program_modules ScopeName.Map.empty
  in
  let scope_lookup =
    List.fold_left (Fun.flip add_scope_lookup) scope_lookup all_scopes
  in
  let tctx = { ctx; scope_structs; module_lookup; scope_lookup } in
  let add_scope_sjump m (scope : _ scope_decl) =
    let _, pos = ScopeName.get_info scope.scope_decl_name in
    PMap.add pos
      (Scope_decl (ScopeName.Map.find scope.scope_decl_name scope_lookup))
      m
  in
  let m =
    ModuleName.Map.fold
      (fun _m_name decl_map acc ->
        ScopeName.Map.fold
          (fun _sname scope acc ->
            let scope = Mark.remove scope in
            let acc = traverse_scope_sig tctx scope acc in
            add_scope_sjump acc scope)
          decl_map acc)
      prog.program_modules m
  in
  let m = List.fold_left add_scope_sjump m all_scopes in
  let m = TopdefName.Map.fold (traverse_topdef tctx) prog.program_topdefs m in
  let m =
    List.fold_left (fun m scope -> traverse_scope tctx scope m) m all_scopes
  in
  traverse_ctx tctx m, tctx

let add_scope_definitions
    (tctx : traversal_ctxt)
    (surface : Surface.Ast.program)
    (pmap : PMap.acc) =
  let rec process vars_acc = function
    | Surface.Ast.CodeBlock { code; _ } ->
      List.fold_left
        (fun vars item ->
          match Mark.remove item with
          | Surface.Ast.ScopeUse s_use -> (
            let pos =
              Mark.get s_use.scope_use_name
              |> fun p -> Pos.overwrite_law_info p []
            in
            (* On a partial result, the header may name a scope that name
               resolution dropped. *)
            let sjump_opt =
              match
                Ident.Map.find_opt
                  (Mark.remove s_use.scope_use_name)
                  tctx.ctx.local.typedefs
              with
              | Some (TScope (scope_uid, _)) ->
                ScopeName.Map.find_opt scope_uid tctx.scope_lookup
              | _ -> None
            in
            match sjump_opt with
            | None -> vars
            | Some sjump -> PMap.add pos (Scope_def sjump) vars)
          | AbstractTypeDecl _ | ScopeDecl _ | StructDecl _ | EnumDecl _
          | Topdef _ ->
            vars)
        vars_acc code
    | LawHeading (_, ls) -> List.fold_left process vars_acc ls
    | LawInclude _ | ModuleDef _ | ModuleUse _ | LawText _ -> vars_acc
  in
  List.fold_left process pmap surface.program_items

let populate_modules
    input_src
    (modules_contents : Surface.Ast.module_content ModuleName.Map.t)
    (prog : typed program)
    (surface : Surface.Ast.program)
    (acc : PMap.acc) : PMap.acc * (ModuleName.t -> mjump) =
  let module C = Map.Make (String) in
  let convert_map =
    let init_map =
      match prog.program_module_name with
      | None -> C.empty
      | Some (m, _) -> C.singleton (ModuleName.to_string m) m
    in
    ModuleName.Map.fold
      (fun mname _ acc -> C.add (ModuleName.to_string mname) mname acc)
      prog.program_modules init_map
  in
  let process_module_use
      acc
      { Surface.Ast.mod_use_name = name, pname; mod_use_alias = alias, palias }
      =
    try
      let name = String.to_ascii name in
      let alias = String.to_ascii alias in
      let mname = C.find name convert_map in
      let mname_pos = Mark.get (ModuleName.get_info mname) in
      let interface = ModuleName.Map.find mname modules_contents in
      let alias = if alias <> name then Some alias else None in
      let mjump = make_mjump mname interface ?alias in
      let acc =
        if Option.is_some alias then PMap.add palias (Module_decl mjump) acc
        else acc
      in
      let acc = PMap.add pname (Module_decl mjump) acc in
      PMap.add mname_pos (Module_def mjump) acc
    with exn ->
      Log.warn (fun m ->
          m "exception %s while processing module use" (Printexc.to_string exn));
      acc
  in
  let itf_lookup =
    let itf_map =
      ModuleName.Map.mapi
        (fun mname itf ->
          let alias =
            List.find_map
              (fun { Surface.Ast.mod_use_name; mod_use_alias } ->
                if
                  ModuleName.to_string mname = fst mod_use_name
                  && mod_use_name <> mod_use_alias
                then Some (fst mod_use_alias)
                else None)
              surface.program_used_modules
          in
          itf, alias)
        modules_contents
    in
    fun mname ->
      let interface, alias = ModuleName.Map.find mname itf_map in
      make_mjump mname interface ?alias
  in
  let acc =
    match surface.program_module with
    | None -> acc
    | Some { module_name; module_is_external = _ } -> (
      try
        let name = String.to_ascii (Mark.remove module_name) in
        let mname = C.find name convert_map in
        let is_stdlib =
          ModuleName.Map.find_opt mname modules_contents
          |> Option.map (fun c -> c.Surface.Ast.module_is_stdlib)
          |> Option.value ~default:false
        in
        let interface =
          Surface.Parser_driver.load_interface ~is_stdlib input_src
        in
        let pos = Mark.get module_name in
        let mjump = make_mjump mname interface in
        PMap.add pos (Module_def mjump) acc
      with exn ->
        (* Ignore errors, the current file might be *)
        Log.warn (fun m ->
            m "exception %s while loading current file's module signature"
              (Printexc.to_string exn));
        acc)
  in
  List.fold_left process_module_use acc surface.program_used_modules, itf_lookup

let populate
    input_src
    (ctx : Desugared.Name_resolution.context)
    (modules_contents : Surface.Ast.module_content ModuleName.Map.t)
    (surface : Surface.Ast.program)
    (prog : typed program) : t =
  let acc, mod_lookup =
    populate_modules input_src modules_contents prog surface PMap.empty_acc
  in
  let acc, tctx = traverse ctx mod_lookup prog acc in
  let acc = add_scope_definitions tctx surface acc in
  let pos_map = PMap.finalize acc in
  let add f = function None -> Some (f empty_lookup) | Some v -> Some (f v) in
  let add_def p =
    add (fun v ->
        {
          v with
          definitions =
            (match v.definitions with
            | None -> Some [p]
            | Some l -> Some (p :: l));
        })
  in
  let add_decl p = add (fun v -> { v with declaration = Some p }) in
  let add_usage p =
    add (fun v ->
        {
          v with
          usages =
            (match v.usages with None -> Some [p] | Some l -> Some (p :: l));
        })
  in
  let add_type p =
    add (fun v ->
        {
          v with
          types =
            (match v.types with None -> Some [p] | Some l -> Some (p :: l));
        })
  in
  let lookup_table =
    PMap.fold
      (fun p data tbl ->
        PMap.DS.fold
          (fun x tbl ->
            let res =
              match x with
              | Topdef jump ->
                Some ((fun m -> add_def p m |> add_decl p), jump.hash)
              | Definition jump -> Some (add_def p, jump.hash)
              | Declaration jump -> Some (add_decl p, jump.hash)
              | Usage jump -> Some (add_usage p, jump.hash)
              | Type jump -> Some (add_type p, jump.hash)
              | Scope_use { hash; _ } -> Some (add_usage p, hash)
              | Scope_def { hash; _ } -> Some (add_decl p, hash)
              | Scope_decl { hash; _ } ->
                Some ((fun m -> add_decl p m |> add_type p), hash)
              | Module_use { hash; _ } -> Some (add_usage p, hash)
              | Module_decl { hash; _ } -> Some (add_decl p, hash)
              | Module_def { hash; _ } -> Some (add_def p, hash)
              | Literal _ -> None
            in
            match res with
            | Some (add, hash) -> LTable.update hash add tbl
            | _ -> tbl)
          data tbl)
      pos_map LTable.empty
  in
  { pos_map; lookup_table }

let lookup (tables : t) (p : Pos.t) : lookup_entry list =
  let proj = function
    | Topdef j | Definition j | Declaration j | Usage j | Type j ->
      LTable.find_opt j.hash tables.lookup_table
    | Scope_use { hash; _ }
    | Scope_def { hash; _ }
    | Scope_decl { hash; _ }
    | Module_use { hash; _ }
    | Module_decl { hash; _ }
    | Module_def { hash; _ } ->
      LTable.find_opt hash tables.lookup_table
    | Literal _ -> None
  in
  PMap.lookup p tables.pos_map
  |> function None -> [] | Some s -> List.filter_map proj (PMap.DS.elements s)

type type_lookup =
  | Expr of typ
  | Type of typ
  | Scope of typed Scopelang.Ast.scope_decl
  | Module of (Surface.Ast.module_content * string option)

module Ord_lookup = Set.Make (struct
  type t = type_lookup

  let compare l r =
    match l, r with
    | Module _, Module _ -> 0
    | Module _, _ -> 1
    | _, Module _ -> -1
    | Scope _, Scope _ -> 0
    | Scope _, _ -> 1
    | _, Scope _ -> -1
    | Type _, Type _ -> 0
    | Type _, _ -> 1
    | _, Type _ -> -1
    | Expr _, Expr _ -> 0
end)

let lookup_type (tables : t) (p : Pos.t) :
    (Linol_lwt.Range.t * Ord_lookup.t) option =
  let proj = function
    | Topdef j | Definition j | Declaration j | Usage j -> Expr j.typ
    | Type j -> Type j.typ
    | Literal typ -> Expr typ
    | Scope_use { scope_decl; _ }
    | Scope_def { scope_decl; _ }
    | Scope_decl { scope_decl; _ } ->
      Scope scope_decl
    | Module_use { mcontent; alias; _ }
    | Module_decl { mcontent; alias; _ }
    | Module_def { mcontent; alias; _ } ->
      Module (mcontent, alias)
  in
  PMap.lookup_with_range p tables.pos_map
  |> function
  | None -> None
  | Some (r, d) ->
    Some
      ( r,
        List.fold_left
          (fun acc v -> Ord_lookup.add (proj v) acc)
          Ord_lookup.empty (PMap.DS.elements d) )

let var_to_symbol (p : Pos.t) (var : var) : Linol_lwt.SymbolInformation.t option
    =
  let open Linol_lwt in
  let res =
    match var with
    | Topdef v -> Some (v.name, SymbolKind.Constant)
    | Definition v -> Some (v.name, Function)
    | Declaration v -> Some (v.name, Interface)
    | Usage v -> Some (v.name, Variable)
    | Scope_use v -> Some (v.name, Function)
    | Scope_def v -> Some (v.name, Function)
    | Scope_decl v -> Some (v.name, Interface)
    | Module_use v | Module_decl v | Module_def v -> Some (v.name, Module)
    | Type _ | Literal _ -> None
  in
  Option.map
    (fun (name, (kind : SymbolKind.t)) ->
      let location =
        Location.create ~range:(range_of_pos p)
          ~uri:(DocumentUri.of_path (Pos.get_file p))
      in
      Linol_lwt.SymbolInformation.create ~kind ~name ~location ())
    res
