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

(** Where a value goes. *)
type use = Input of t | Assertion  (** an expected value of an output *)

(** How a value of a struct is given. *)
type representation =
  | Call of ScopeName.t  (** [output of S with { -- x: ... }] *)
  | Literal  (** [S { -- y: ... }], or any other struct's literal *)

(** Why a value cannot be given. [refusal_to_string] words it. *)
type refusal =
  | Unsupported of string
      (** A type no editor gives, e.g. ["function type"]. *)
  | Function_in_results of { scope : ScopeName.t; asserted : bool }
      (** No literal of [scope]'s results, and no call either: "run with", or an
          expected value when [asserted]. *)
  | Cannot_enter_input of {
      scope : ScopeName.t;
      var : string;
      because : refusal;
    }
      (** In the test editor: no literal of [scope]'s results, and no call since
          its input [var] cannot be entered. *)
  | Unknown_inputs of ScopeName.t
      (** In the test editor: no literal of the scope's results, and no call
          since its inputs are unknown. *)
  | Calls_itself of ScopeName.t
      (** In the test editor: no literal of the scope's results, and no call
          since it would contain itself. *)
  | In_variable of { var : string; because : refusal }
      (** [can_test]: the tested scope's [var] cannot be given or expected. *)

val refusal_to_string : refusal -> string

type input = { name : string; typ : typ; is_context : bool }

val representation :
  use ->
  decl_ctx ->
  scope_inputs:(ScopeName.t -> input list option) ->
  StructName.t ->
  (representation, refusal) result
(** How a value of this struct is given. Only a scope's results have a choice;
    any other struct is a [Literal].

    A literal of a scope's results is possible when they hold no function,
    however deep; a call, when the test editor can enter every input of the
    scope ([scope_inputs]: [None] if unknown) but its context variables: one it
    cannot enter is left out of the call, and keeps its default; and when the
    scope's inputs or results do not lead back to it. Hence:
    - an input, in the test editor: a call if possible, else a literal if
      possible, else refused;
    - an input, in "run with": a literal if possible, else refused;
    - an expected value of an output ([Assertion]), in either editor: the same;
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

val can_represent :
  t ->
  decl_ctx ->
  scope_inputs:(ScopeName.t -> input list option) ->
  typ ->
  (unit, refusal) result
(** Can an input of this type be given in this editor? *)

val can_assert : decl_ctx -> typ -> (unit, refusal) result
(** Can a value of this type be expected for an output? *)

val all_scopes : Desugared.Ast.program -> Desugared.Ast.scope ScopeName.Map.t
(** The program's scopes and those of the modules it uses. *)

val call_arguments :
  decl_ctx ->
  scope_inputs:(ScopeName.t -> input list option) ->
  ScopeName.t ->
  input list
(** The inputs a call to this scope offers: all but the context variables the
    test editor cannot enter. Fails if [scope_inputs] does not know the scope.
*)

val inputs : Desugared.Ast.scope -> input list
(** What a scope takes, context variables included. *)

val find_inputs :
  Desugared.Ast.scope ScopeName.Map.t -> ScopeName.t -> input list option
(** [inputs] of a scope found in the map, for [scope_inputs]. *)

val can_test :
  t -> Desugared.Ast.program -> Desugared.Ast.scope -> (unit, refusal) result
(** Can the editor give every input of the scope and expect every output? If
    not, an [In_variable] naming the variable. *)
