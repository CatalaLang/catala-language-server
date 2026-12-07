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

let scope_to_call decl_ctx name =
  if not (holds_function decl_ctx (TStruct name, Pos.void)) then None
  else
    ScopeName.Map.fold
      (fun scope info acc ->
        if StructName.equal info.out_struct_name name then Some scope else acc)
      decl_ctx.ctx_scopes None

type editor = Test_editor | Run_with

(* Without [scope_inputs] ("run with", outputs), calls are refused. *)
let rec why_not_typ ?scope_inputs decl_ctx (ty : typ) : string option =
  let why = why_not_typ ?scope_inputs decl_ctx in
  let first f l = List.find_map f l in
  match Mark.remove ty with
  | TLit TUnit -> Some "unit type"
  | TLit TPos -> Some "position type"
  | TLit _ -> None
  | TTuple l -> first why l
  | TStruct name -> (
    match scope_to_call decl_ctx name, scope_inputs with
    | Some scope, Some inputs_of -> (
      match inputs_of scope with
      | Some inputs -> first why inputs
      | None -> Some "a scope's results, its inputs unknown")
    | Some _, None -> Some "a scope's results"
    | None, _ ->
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

let why_not_input editor decl_ctx ~scope_inputs =
  match editor with
  | Test_editor -> why_not_typ ~scope_inputs decl_ctx
  | Run_with -> why_not_typ decl_ctx

let why_not_output decl_ctx = why_not_typ decl_ctx
