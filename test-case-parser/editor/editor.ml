(* This file is part of the Catala project. Copyright (C) 2026 Inria.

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

type Pos.attr += TestUi
type Pos.attr += Uid of string
type Pos.attr += TestDescription of string
type Pos.attr += TestTitle of string
type Pos.attr += ArrayItemLabel of string
type t = Test_editor | Run_with
type use = Input of t | Assertion
type representation = Call of ScopeName.t | Literal

type refusal =
  | Unsupported of string
  | Function_in_results of { scope : ScopeName.t; use : use }
  | Cannot_enter_input of {
      scope : ScopeName.t;
      var : string;
      because : refusal;
    }
  | Unknown_inputs of ScopeName.t
  | Calls_itself of ScopeName.t
  | In_variable of { var : string; because : refusal }

let rec refusal_to_string = function
  | Unsupported what -> what
  | Function_in_results { scope; use } ->
    Printf.sprintf "%s's results hold a function, which %s"
      (ScopeName.to_string scope)
      (match use with
      | Assertion -> "an expected value can't write"
      | Input _ -> "\"run with\" can't pass")
  | Cannot_enter_input { scope; var; because = Unsupported what } ->
    no_call scope (Printf.sprintf "its input %s has a %s" var what)
  | Cannot_enter_input { scope; var; because } ->
    no_call scope (Printf.sprintf "its input %s can't be given" var)
    ^ "; "
    ^ refusal_to_string because
  | Unknown_inputs scope -> no_call scope "its inputs are unknown"
  | Calls_itself scope -> no_call scope "the call would contain itself"
  | In_variable { var; because } ->
    Printf.sprintf "%s: %s" var (refusal_to_string because)

and no_call scope why =
  Printf.sprintf "%s can't be called (%s) and its results hold a function"
    (ScopeName.to_string scope)
    why

type input = { name : string; typ : typ; is_context : bool }

let rec has_function decl_ctx (ty : typ) =
  let has = has_function decl_ctx in
  match Mark.remove ty with
  | TArrow _ -> true
  | TTuple l -> List.exists has l
  | TStruct n ->
    StructField.Map.exists
      (fun _ t -> has t)
      (StructName.Map.find n decl_ctx.ctx_structs)
  | TEnum n ->
    EnumConstructor.Map.exists
      (fun _ t -> has t)
      (EnumName.Map.find n decl_ctx.ctx_enums)
  | TOption t | TArray t | TDefault t -> has t
  | _ -> false

let scope_of_results decl_ctx name =
  ScopeName.Map.fold
    (fun scope info acc ->
      if StructName.equal info.out_struct_name name then Some scope else acc)
    decl_ctx.ctx_scopes None

(* Not looking inside the results found. *)
let rec scopes_in decl_ctx acc (ty : typ) =
  let fold = List.fold_left (scopes_in decl_ctx) in
  match Mark.remove ty with
  | TStruct n -> (
    match scope_of_results decl_ctx n with
    | Some scope -> ScopeName.Set.add scope acc
    | None ->
      fold acc
        (List.map snd
           (StructField.Map.bindings
              (StructName.Map.find n decl_ctx.ctx_structs))))
  | TEnum n ->
    fold acc
      (List.map snd
         (EnumConstructor.Map.bindings (EnumName.Map.find n decl_ctx.ctx_enums)))
  | TTuple l -> fold acc l
  | TOption t | TArray t | TDefault t -> scopes_in decl_ctx acc t
  | _ -> acc

(* Describing a call goes into the scope's inputs, a literal into its results:
   if they lead back to the scope, a call would be described forever. Refusing
   the call in the whole cycle leaves literals, which types do not let recurse.
*)
let calls_itself decl_ctx ~scope_inputs scope =
  let scopes_of = List.fold_left (scopes_in decl_ctx) ScopeName.Set.empty in
  let inputs s =
    List.map (fun i -> i.typ) (Option.value ~default:[] (scope_inputs s))
  in
  let next s =
    let results = (ScopeName.Map.find s decl_ctx.ctx_scopes).out_struct_name in
    scopes_of
      (inputs s
      @ List.map snd
          (StructField.Map.bindings
             (StructName.Map.find results decl_ctx.ctx_structs)))
  in
  let rec reaches seen = function
    | [] -> false
    | s :: _ when ScopeName.equal s scope -> true
    | s :: todo when ScopeName.Set.mem s seen -> reaches seen todo
    | s :: todo ->
      reaches (ScopeName.Set.add s seen) (ScopeName.Set.elements (next s) @ todo)
  in
  reaches ScopeName.Set.empty
    (ScopeName.Set.elements (scopes_of (inputs scope)))

let rec first f = function
  | [] -> Ok ()
  | x :: l -> ( match f x with Ok () -> first f l | error -> error)

let rec represent use ~scope_inputs decl_ctx (ty : typ) =
  let represent = represent use ~scope_inputs decl_ctx in
  let unsupported what = Error (Unsupported what) in
  match Mark.remove ty with
  | TLit TUnit -> unsupported "unit type"
  | TLit TPos -> unsupported "position type"
  | TLit _ -> Ok ()
  | TTuple l -> first represent l
  | TStruct name -> (
    match representation use decl_ctx ~scope_inputs name with
    | Error _ as refused -> refused
    | Ok (Call _) -> Ok ()
    | Ok Literal ->
      first
        (fun (_, t) -> represent t)
        (StructField.Map.bindings
           (StructName.Map.find name decl_ctx.ctx_structs)))
  | TEnum name ->
    first
      (fun (_, t) ->
        (* a constructor without payload carries unit *)
        match Mark.remove t with
        | TLit TUnit -> Ok ()
        | _ -> represent t)
      (EnumConstructor.Map.bindings (EnumName.Map.find name decl_ctx.ctx_enums))
  | TOption t | TArray t -> represent t
  | TArrow _ -> unsupported "function type"
  | TDefault _ -> unsupported "default type"
  | TForAll _ -> unsupported "wildcard type"
  | TVar _ -> unsupported "type variable"
  | TClosureEnv -> unsupported "closure type"
  | TError -> unsupported "error type"
  | TAbstract _ -> unsupported "abstract type"

and representation use decl_ctx ~scope_inputs name =
  match scope_of_results decl_ctx name with
  | None -> Ok Literal
  | Some scope -> (
    let call = callable decl_ctx ~scope_inputs scope in
    let fn_in_inputs = Result.is_error call
    and fn_in_results = has_function decl_ctx (TStruct name, Pos.void) in
    match use, fn_in_inputs, fn_in_results with
    | Input Test_editor, false, _ -> Ok (Call scope)
    | Input Test_editor, true, false -> Ok Literal
    | Input Run_with, _, false -> Ok Literal
    | Assertion, _, false -> Ok Literal
    | Input Test_editor, true, true -> Error (Result.get_error call)
    | (Input Run_with | Assertion), _, true ->
      Error (Function_in_results { scope; use }))

and callable decl_ctx ~scope_inputs scope =
  match scope_inputs scope with
  | None -> Error (Unknown_inputs scope)
  | Some _ when calls_itself decl_ctx ~scope_inputs scope ->
    Error (Calls_itself scope)
  | Some inputs ->
    first
      (fun i ->
        if i.is_context then Ok ()
        else
          Result.map_error
            (fun because -> Cannot_enter_input { scope; var = i.name; because })
            (represent (Input Test_editor) ~scope_inputs decl_ctx i.typ))
      inputs

let can_represent editor decl_ctx ~scope_inputs =
  represent (Input editor) ~scope_inputs decl_ctx

let can_assert decl_ctx =
  represent Assertion ~scope_inputs:(fun _ -> None) decl_ctx

let offered_inputs editor decl_ctx ~scope_inputs =
  List.filter (fun i ->
      (not i.is_context)
      (* the interpreter reads no JSON input for a scope taking a function,
         even one left out *)
      || editor = Run_with
      || Result.is_ok (can_represent editor decl_ctx ~scope_inputs i.typ))

module I = Desugared.Ast

let all_scopes (prg : I.program) =
  let add (m : I.modul) acc =
    ScopeName.Map.union (fun _ sc _ -> Some sc) m.module_scopes acc
  in
  ModuleName.Map.fold
    (fun _ m acc -> add m acc)
    prg.program_modules
    (add prg.program_root ScopeName.Map.empty)

(* Desugared, not Scopelang: Scopelang wraps a context variable's type in a
   default, the user enters the declared type. *)
let io_vars (scope : I.scope) =
  I.ScopeDef.Map.fold
    (fun ((v, _), kind) (sdef : I.scope_def) acc ->
      match kind with
      | I.ScopeDef.SubScopeInput _ -> acc
      | I.ScopeDef.Var _ ->
        let input = Mark.remove sdef.scope_def_io.io_input in
        let is_output = Mark.remove sdef.scope_def_io.io_output in
        if input <> NoInput || is_output then
          (ScopeVar.to_string v, sdef.scope_def_typ, input, is_output) :: acc
        else acc)
    scope.scope_defs []
  |> List.rev

let inputs scope =
  List.filter_map
    (fun (name, typ, input, _) ->
      match input with
      | Catala_runtime.NoInput -> None
      | OnlyInput -> Some { name; typ; is_context = false }
      | Reentrant -> Some { name; typ; is_context = true })
    (io_vars scope)

let find_inputs scopes s = Option.map inputs (ScopeName.Map.find_opt s scopes)

let can_test editor (prg : I.program) (scope : I.scope) =
  let decl_ctx = prg.program_ctx in
  let scope_inputs = find_inputs (all_scopes prg) in
  let ( let* ) = Result.bind in
  let in_variable var =
    Result.map_error (fun because -> In_variable { var; because })
  in
  let* () =
    first
      (fun i ->
        in_variable i.name (can_represent editor decl_ctx ~scope_inputs i.typ))
      (offered_inputs editor decl_ctx ~scope_inputs (inputs scope))
  in
  first
    (fun (var, ty, _, is_output) ->
      if is_output then in_variable var (can_assert decl_ctx ty) else Ok ())
    (io_vars scope)
