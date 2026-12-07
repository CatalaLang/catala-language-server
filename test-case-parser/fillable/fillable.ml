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

type editor = Test_editor | Run_with

let rec why_not_typ decl_ctx (ty : typ) : string option =
  let why = why_not_typ decl_ctx in
  let first f l = List.find_map f l in
  match Mark.remove ty with
  | TLit TUnit -> Some "unit type"
  | TLit TPos -> Some "position type"
  | TLit _ -> None
  | TTuple l -> first why l
  | TStruct name ->
    first
      (fun (_, t) -> why t)
      (StructField.Map.bindings (StructName.Map.find name decl_ctx.ctx_structs))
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

let why_not_input (_ : editor) decl_ctx = why_not_typ decl_ctx
let why_not_output decl_ctx = why_not_typ decl_ctx
