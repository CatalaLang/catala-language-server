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

(** Where a value goes: an input that this editor fills, or an expected output,
    which every editor writes as a literal. *)
type role = Input of t | Output

type form =
  | Call of ScopeName.t  (** [output of S with { -- x: ... }] *)
  | Literal  (** [S { -- y: ... }], or any other struct's literal *)

type input = { name : string; typ : typ; is_context : bool }

val scope_value_form :
  role ->
  decl_ctx ->
  scope_inputs:(ScopeName.t -> input list option) ->
  StructName.t ->
  (form, string) result
(** How a value of this struct is entered, or why it cannot be. Only a scope's
    results have a choice; any other struct is a [Literal].

    A literal of a scope's results can be written when they hold no function,
    however deep; a call, when the test editor can enter every input of the
    scope ([scope_inputs]: [None] if unknown) but its context variables: one it
    cannot enter is left out of the call, and keeps its default. Hence:
    - an input, in the test editor: a call if it can be entered, else a literal
      if it can be written, else refused;
    - an input, in "run with": a literal if it can be written, else refused;
    - an expected output, in either editor: the same;
    - a struct that is no scope's results: a literal.

    With
    {v
    declaration scope S:
      input x content integer
      output y content integer
    declaration scope T:
      input s content S
      output z content integer
    v}
    the test editor gives [s] as [output of S with { -- x: 1 }], "run with" as
    S's results, [y] given; if S declared
    [output y content integer depends on n content integer], only the test
    editor could give it; if [x] were a function too, neither. A function
    context variable of S changes none of this: the call leaves it out. *)

val why_not_input :
  t ->
  decl_ctx ->
  scope_inputs:(ScopeName.t -> input list option) ->
  typ ->
  string option
(** [None] when the user can, else why. *)

val why_not_output : decl_ctx -> typ -> string option

val all_scopes : Desugared.Ast.program -> Desugared.Ast.scope ScopeName.Map.t
(** The program's scopes and those of the modules it uses. *)

val call_inputs :
  decl_ctx ->
  scope_inputs:(ScopeName.t -> input list option) ->
  ScopeName.t ->
  input list
(** The inputs a call to this scope offers: all but the context variables the
    test editor cannot enter. Fails if [scope_inputs] does not know the scope.
*)

val inputs : Desugared.Ast.scope -> input list
(** What a scope takes, context variables included. *)

val inputs_in :
  Desugared.Ast.scope ScopeName.Map.t -> ScopeName.t -> input list option
(** [inputs] of a scope found in the map, for [scope_inputs]. *)

val why_not : t -> Desugared.Ast.program -> Desugared.Ast.scope -> string option
(** [None] when the editor can enter every input of the scope and show every
    output, else why, naming the variable. *)
