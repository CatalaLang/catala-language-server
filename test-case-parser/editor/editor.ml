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
type representation = Call of ScopeName.t | Literal

type refusal =
  | Unsupported of string
  | Function_in_results of { scope : ScopeName.t; asserted : bool }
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
  | Function_in_results { scope; asserted } ->
    Printf.sprintf "the results of %s hold a function, which %s"
      (ScopeName.to_string scope)
      (if asserted then "an expected value cannot write"
       else "\"run with\" cannot pass")
  | Cannot_enter_input { scope; var; because } ->
    Printf.sprintf
      "the results of %s hold a function, so only a call gives them, but its \
       input %s cannot be entered (%s)"
      (ScopeName.to_string scope)
      var
      (refusal_to_string because)
  | Unknown_inputs scope ->
    Printf.sprintf
      "the results of %s hold a function, so only a call gives them, but its \
       inputs are unknown"
      (ScopeName.to_string scope)
  | Calls_itself scope ->
    Printf.sprintf
      "the results of %s hold a function, so only a call gives them, but a \
       call to it would contain itself"
      (ScopeName.to_string scope)
  | In_variable { var; because } ->
    Printf.sprintf "%s (%s)" (refusal_to_string because) var

type use = Input of t | Assertion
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

let results_of decl_ctx name =
  ScopeName.Map.fold
    (fun scope info acc ->
      if StructName.equal info.out_struct_name name then Some scope else acc)
    decl_ctx.ctx_scopes None

(* The scopes whose results a value of this type holds, not looking inside
   them. *)
let rec results_in decl_ctx acc (ty : typ) =
  let fold = List.fold_left (results_in decl_ctx) in
  match Mark.remove ty with
  | TStruct n -> (
    match results_of decl_ctx n with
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
  | TOption t | TArray t | TDefault t -> results_in decl_ctx acc t
  | _ -> acc

(* Describing a call goes into the scope's inputs, a literal into its results:
   if they lead back to the scope, a call would be described forever. Refusing
   the call in the whole cycle leaves literals, which types do not let recurse.
*)
let calls_itself decl_ctx ~scope_inputs scope =
  let scopes_in = List.fold_left (results_in decl_ctx) ScopeName.Set.empty in
  let inputs s =
    List.map (fun i -> i.typ) (Option.value ~default:[] (scope_inputs s))
  in
  let next s =
    let results = (ScopeName.Map.find s decl_ctx.ctx_scopes).out_struct_name in
    scopes_in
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
    (ScopeName.Set.elements (scopes_in (inputs scope)))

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
  match results_of decl_ctx name with
  | None -> Ok Literal
  | Some scope -> (
    let literal refusal =
      if has_function decl_ctx (TStruct name, Pos.void) then Error refusal
      else Ok Literal
    in
    match use with
    | Input Test_editor -> (
      match callable decl_ctx ~scope_inputs scope with
      | Ok () -> Ok (Call scope)
      | Error why -> literal why)
    | Input Run_with ->
      literal (Function_in_results { scope; asserted = false })
    | Assertion -> literal (Function_in_results { scope; asserted = true }))

and callable decl_ctx ~scope_inputs scope =
  match scope_inputs scope with
  | None -> Error (Unknown_inputs scope)
  | Some _ when calls_itself decl_ctx ~scope_inputs scope ->
    Error (Calls_itself scope)
  | Some inputs ->
    first
      (fun i ->
        (* a context variable the call cannot give keeps its default *)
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

let call_arguments decl_ctx ~scope_inputs scope =
  List.filter
    (fun i ->
      (not i.is_context)
      || Result.is_ok (can_represent Test_editor decl_ctx ~scope_inputs i.typ))
    (Option.get (scope_inputs scope))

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
  first
    (fun (var, ty, input, is_output) ->
      Result.map_error
        (fun because -> In_variable { var; because })
        (let* () =
           if input <> Catala_runtime.NoInput then
             can_represent editor decl_ctx ~scope_inputs ty
           else Ok ()
         in
         if is_output then can_assert decl_ctx ty else Ok ()))
    (io_vars scope)
