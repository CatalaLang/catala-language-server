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

type use = Input of t | Assertion  (** an expected value of an output *)

(** How a value of a struct is given. *)
type representation =
  | Call of ScopeName.t  (** [output of S with { -- x: ... }] *)
  | Literal  (** [S { -- y: ... }], or any other struct's literal *)

(** Why a value cannot be given. [refusal_to_string] words it. *)
type refusal =
  | Unsupported of string
      (** A type no editor gives, e.g. ["function type"]. *)
  | Function_in_results of { scope : ScopeName.t; use : use }
      (** No literal of [scope]'s results, and [use] allows no call. *)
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
      (** [can_test]: the tested scope's input [var] cannot be given. *)

val refusal_to_string : refusal -> string

type input = { name : string; typ : typ; is_context : bool }

val representation :
  use ->
  decl_ctx ->
  scope_inputs:(ScopeName.t -> input list option) ->
  StructName.t ->
  (representation, refusal) result
(** How a value of this struct is given in [use]. A struct that is no scope's
    results is a [Literal].

    How a test gives a value of type S, S being a scope: the value is S's
    results (its outputs). There are two ways to write one.
    - A literal, [S { -- y: 2 }], writes the outputs themselves. It is
      impossible when they hold a function, however deep (an output declared
      [depends on], or a struct, list or option holding one): a test cannot
      write a function.
    - A call, [output of S with { -- x: 1 }], writes S's inputs and lets Catala
      compute the outputs. It is impossible when an input cannot be entered, for
      the same reasons applied recursively (an input whose type is itself a
      scope follows this same rule; [scope_inputs] gives the inputs, [None] if
      unknown). A context variable is the exception: the call can leave it out,
      and S uses its default. A call that would contain itself (S taking,
      through other scopes, its own results) is refused, or it would never end.

    So the two forms fail for independent reasons: the literal because of S's
    outputs, the call because of its inputs. Then:
    - the test editor writes Catala, so it can do both. It prefers the call,
      which is how tests are written by hand and asks for fewer values, and
      falls back on the literal;
    - "run with" passes JSON, which can hold values but not a call: only the
      literal;
    - an expected value (an assertion on an output of the tested scope) is
      compared with what the test computes, so it is given as values: only the
      literal. Without one, that output is left without assertion.

    {v
    declaration scope S:
      input x content integer
      output y content integer
    v}
    gives [output of S with { -- x: 1 }] in the test editor and [S { -- y: 2 }]
    in "run with". Declare
    [output y content integer depends on n content integer] and only the test
    editor can give it, and an output of type S is left without assertion; make
    [x] a function too, and no editor can. *)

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

val offered_inputs :
  t ->
  decl_ctx ->
  scope_inputs:(ScopeName.t -> input list option) ->
  input list ->
  input list
(** The inputs of a scope the editor offers, for a call or for the tested scope:
    in the test editor, all but the context variables it cannot give, which keep
    their default; in "run with", all. *)

val offered_outputs :
  decl_ctx -> (StructField.t * typ) list -> (StructField.t * typ) list
(** The outputs of the tested scope offered for assertion: those [can_assert]
    accepts. The others are left without assertion; the scope stays testable. *)

val inputs : Desugared.Ast.scope -> input list
(** What a scope takes, context variables included. *)

val find_inputs :
  Desugared.Ast.scope ScopeName.Map.t -> ScopeName.t -> input list option
(** [inputs] of a scope found in the map, for [scope_inputs]. *)

val can_test :
  t -> Desugared.Ast.program -> Desugared.Ast.scope -> (unit, refusal) result
(** Can the editor give every input of the scope it offers? If not, an
    [In_variable] naming the variable. Outputs never refuse a scope: see
    [offered_outputs]. *)
