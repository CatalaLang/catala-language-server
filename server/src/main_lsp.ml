(* This file is part of the Catala compiler, a specification language for tax
   and social benefits computation rules. Copyright (C) 2024 Inria, contributor:
   Vincent Botbol <vincent.botbol@inria.fr>

   Licensed under the Apache License, Version 2.0 (the "License"); you may not
   use this file except in compliance with the License. You may obtain a copy of
   the License at

   http://www.apache.org/licenses/LICENSE-2.0

   Unless required by applicable law or agreed to in writing, software
   distributed under the License is distributed on an "AS IS" BASIS, WITHOUT
   WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied. See the
   License for the specific language governing permissions and limitations under
   the License. *)

let () =
  let _options =
    Catala_utils.Global.enforce_options
      ~path_rewrite:(fun rf -> (rf :> string))
        (* FIXME: this still prints warnings on stderr due to [Message] hard-wiring
       [ifprintf] formatters *)
      ~disable_warnings:false ~message_format:Lsp ()
  in
  let err_std =
    let pp_header ppf (log_lvl, h) =
      let l = Option.value ~default:log_lvl (Logs.level ()) in
      if l = Logs.App then Format.fprintf ppf "[LSP] "
      else
        let h =
          Option.value
            ~default:
              (String.capitalize_ascii (Logs.level_to_string (Some log_lvl)))
            h
        in
        match l with
        | Logs.Debug ->
          Format.fprintf ppf "[LSP|%s|%s] " h
            (Utils.get_timestamp ~no_brackets:true ())
        | _ -> Format.fprintf ppf "[LSP|%s] " h
    in
    Logs.format_reporter ~pp_header ~app:Format.err_formatter
      ~dst:Format.err_formatter ()
  in
  Logs.set_reporter err_std;
  ()

type Catala_utils.Pos.attr += Nil

let () =
  (* Dummy registration *)
  Driver.Plugin.register_subcommands "testcase" ~doc:"" ~man:[] [];
  Driver.Plugin.register_attribute ~plugin:"testcase" ~path:["uid"]
    ~contexts:(function
      | Desugared.Name_resolution.Expression _ -> true | _ -> false)
    (fun ~pos:_ _ -> Some Nil);
  Driver.Plugin.register_attribute ~plugin:"testcase" ~path:["testui"]
    ~contexts:(function
      | Desugared.Name_resolution.ScopeDecl -> true | _ -> false)
    (fun ~pos:_ _ -> Some Editor.TestUi);
  (Driver.Plugin.register_attribute ~plugin:"testcase"
     ~path:["test_description"] ~contexts:(function
     | Desugared.Name_resolution.ScopeDecl -> true
     | _ -> false)
  @@ fun ~pos:_ value ->
  match value with
  | Shared_ast.String (s, _pos) -> Some (Editor.TestDescription s)
  | _ -> failwith "unexpected test description");
  (Driver.Plugin.register_attribute ~plugin:"testcase" ~path:["test_title"]
     ~contexts:(function
     | Desugared.Name_resolution.ScopeDecl -> true
     | _ -> false)
  @@ fun ~pos:_ value ->
  match value with
  | Shared_ast.String (s, _pos) -> Some (Editor.TestTitle s)
  | _ -> failwith "unexpected test title");
  Driver.Plugin.register_attribute ~plugin:"testcase" ~path:["array_item_label"]
    ~contexts:(function
    | Desugared.Name_resolution.Expression _ -> true
    | _ -> false)
  @@ fun ~pos:_ value ->
  match value with
  | Shared_ast.String (s, _pos) -> Some (Editor.ArrayItemLabel s)
  | _ -> failwith "unexpected array item label"

let run () =
  Log.debug (fun m ->
      m "Command: %a"
        Format.(pp_print_list ~pp_sep:pp_print_space pp_print_string)
        (Array.to_list Sys.argv));
  let s = new Server.catala_lsp_server in
  let server =
    Linol_lwt.Jsonrpc2.create_stdio (s :> Linol_lwt.Jsonrpc2.server)
  in
  let task = Linol_lwt.Jsonrpc2.run (server ~env:()) in
  match Linol_lwt.run task with
  | () -> ()
  | exception e ->
    Log.err (fun m -> m "uncaught exception: %s" (Printexc.to_string e));
    exit 1

let () = run ()
