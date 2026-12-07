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
  | Test_editor  (** Writes Catala. *)
  | Run_with  (** Passes JSON. *)

val why_not_input : editor -> decl_ctx -> typ -> string option
(** [None] when the user can, else why. *)

val why_not_output : decl_ctx -> typ -> string option
