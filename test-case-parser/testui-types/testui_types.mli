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

type editor =
  | Test_editor  (** Writes Catala, calls included. *)
  | Run_with  (** Passes JSON, which cannot hold a call. *)

val why_cannot_enter :
  editor ->
  decl_ctx ->
  scope_inputs:(ScopeName.t -> typ list option) ->
  typ ->
  string option
(** [None] when the user can, else why. A call can be entered when the called
    scope's inputs can ([scope_inputs]: [None] if unknown). *)

val why_cannot_expect : decl_ctx -> typ -> string option

val scope_to_call : decl_ctx -> StructName.t -> ScopeName.t option
(** The scope to call to build a value of this struct: a scope's results with an
    output declared [depends on] hold a function, which no literal can write. *)
