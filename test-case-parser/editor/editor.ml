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
type role = Input of t | Output
type form = Call of ScopeName.t | Literal
type input = { name : string; typ : typ; is_context : bool }

let rec holds_function decl_ctx (ty : typ) =
  let holds = holds_function decl_ctx in
  match Mark.remove ty with
  | TArrow _ -> true
  | TTuple l -> List.exists holds l
  | TStruct n ->
    StructField.Map.exists
      (fun _ t -> holds t)
      (StructName.Map.find n decl_ctx.ctx_structs)
  | TEnum n ->
    EnumConstructor.Map.exists
      (fun _ t -> holds t)
      (EnumName.Map.find n decl_ctx.ctx_enums)
  | TOption t | TArray t | TDefault t -> holds t
  | _ -> false

let results_of decl_ctx name =
  ScopeName.Map.fold
    (fun scope info acc ->
      if StructName.equal info.out_struct_name name then Some scope else acc)
    decl_ctx.ctx_scopes None

let rec why_not_typ role ~scope_inputs decl_ctx (ty : typ) : string option =
  let why = why_not_typ role ~scope_inputs decl_ctx in
  let first f l = List.find_map f l in
  match Mark.remove ty with
  | TLit TUnit -> Some "unit type"
  | TLit TPos -> Some "position type"
  | TLit _ -> None
  | TTuple l -> first why l
  | TStruct name -> (
    match scope_value_form role decl_ctx ~scope_inputs name with
    | Error why -> Some why
    | Ok (Call _) -> None
    | Ok Literal ->
      first
        (fun (_, t) -> why t)
        (StructField.Map.bindings
           (StructName.Map.find name decl_ctx.ctx_structs)))
  | TEnum name ->
    first
      (fun (_, t) ->
        (* a constructor without payload carries unit *)
        match Mark.remove t with
        | TLit TUnit -> None
        | _ -> why t)
      (EnumConstructor.Map.bindings (EnumName.Map.find name decl_ctx.ctx_enums))
  | TOption t | TArray t -> why t
  | TArrow _ -> Some "function type"
  | TDefault _ -> Some "default type"
  | TForAll _ -> Some "wildcard type"
  | TVar _ -> Some "type variable"
  | TClosureEnv -> Some "closure type"
  | TError -> Some "error type"
  | TAbstract _ -> Some "abstract type"

and scope_value_form role decl_ctx ~scope_inputs name =
  match results_of decl_ctx name with
  | None -> Ok Literal
  | Some scope -> (
    let can_literal = not (holds_function decl_ctx (TStruct name, Pos.void)) in
    let no_literal =
      Printf.sprintf "the results of %s hold a function"
        (ScopeName.to_string scope)
    in
    match role with
    | Input Test_editor -> (
      let why_no_call =
        match scope_inputs scope with
        | None -> Some "its inputs are unknown"
        | Some inputs ->
          List.find_map
            (fun i ->
              (* a context variable the call cannot give keeps its default *)
              if i.is_context then None
              else
                Option.map
                  (Printf.sprintf "its input %s cannot be entered (%s)" i.name)
                  (why_not_typ role ~scope_inputs decl_ctx i.typ))
            inputs
      in
      match why_no_call with
      | None -> Ok (Call scope)
      | Some _ when can_literal -> Ok Literal
      | Some why ->
        Error
          (Printf.sprintf "%s, so only a call gives them, but %s" no_literal why)
      )
    | Input Run_with | Output ->
      if can_literal then Ok Literal
      else
        Error
          (Printf.sprintf "%s, which %s" no_literal
             (match role with
             | Input _ -> "\"run with\" cannot pass"
             | Output -> "an expected value cannot write")))

let why_not_input editor decl_ctx ~scope_inputs =
  why_not_typ (Input editor) ~scope_inputs decl_ctx

let why_not_output decl_ctx =
  why_not_typ Output ~scope_inputs:(fun _ -> None) decl_ctx

let call_inputs decl_ctx ~scope_inputs scope =
  List.filter
    (fun i ->
      (not i.is_context)
      || why_not_input Test_editor decl_ctx ~scope_inputs i.typ = None)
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

let inputs_in scopes s = Option.map inputs (ScopeName.Map.find_opt s scopes)

let why_not editor (prg : I.program) (scope : I.scope) =
  let scope_inputs = inputs_in (all_scopes prg) in
  List.find_map
    (fun (name, ty, input, is_output) ->
      let why =
        match
          if input <> Catala_runtime.NoInput then
            why_not_input editor prg.program_ctx ~scope_inputs ty
          else None
        with
        | None when is_output -> why_not_output prg.program_ctx ty
        | why -> why
      in
      Option.map (fun why -> Printf.sprintf "%s (%s)" why name) why)
    (io_vars scope)
