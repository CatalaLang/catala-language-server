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

(** What a user can give in the test editor or "run with", for both the LSP's
    pickers and the testcase plugin. *)

open Shared_ast
open Catala_utils

type Pos.attr += TestUi
type Pos.attr += Uid of string
type Pos.attr += TestDescription of string
type Pos.attr += TestTitle of string
type Pos.attr += ArrayItemLabel of string

type t =
  | Test_editor  (** Writes Catala, calls included. *)
  | Run_with  (** Passes JSON, which cannot hold a call. *)

val why_not_input :
  t ->
  decl_ctx ->
  scope_inputs:(ScopeName.t -> typ list option) ->
  typ ->
  string option
(** [None] when the user can, else why. A call can be entered when the called
    scope's inputs can ([scope_inputs]: [None] if unknown). *)

val why_not_output : decl_ctx -> typ -> string option

val scope_to_call : decl_ctx -> StructName.t -> ScopeName.t option
(** The scope to call to build a value of this struct: a scope's results with an
    output declared [depends on] hold a function, which no literal can write. *)

val all_scopes : Desugared.Ast.program -> Desugared.Ast.scope ScopeName.Map.t
(** The program's scopes and those of the modules it uses. *)

val io_typs : outputs:bool -> Desugared.Ast.scope -> typ list
(** The types of what a scope takes, context variables included, and with
    [outputs] of what it gives. *)

val why_not : t -> Desugared.Ast.program -> Desugared.Ast.scope -> string option
(** [None] when the editor can enter every input of the scope and show every
    output, else why, naming the variable. *)
