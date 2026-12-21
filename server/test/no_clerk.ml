(* This file is part of the Catala compiler, a specification language for tax
   and social benefits computation rules.

   Licensed under the Apache License, Version 2.0 (the "License"); you may not
   use this file except in compliance with the License. You may obtain a copy of
   the License at

   http://www.apache.org/licenses/LICENSE-2.0

   Unless required by applicable law or agreed to in writing, software
   distributed under the License is distributed on an "AS IS" BASIS, WITHOUT
   WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied. See the
   License for the specific language governing permissions and limitations under
   the License. *)

(* A project without a clerk.toml must include its own directory, whatever the
   server's working directory is. Editors such as Zed do not start the server
   in the project directory; the file was then ignored and got no
   diagnostics. *)

open Catala_utils
open Server_types

let fresh_dir name =
  let dir = Filename.temp_file name "" in
  Sys.remove dir;
  Sys.mkdir dir 0o755;
  dir

let () =
  Tezt.Test.register ~__FILE__
    ~title:"no clerk.toml: include dirs follow the project, not the cwd"
    ~tags:["unit"; "projects"] (fun () ->
      let project_dir = fresh_dir "catala_lsp_no_clerk" in
      let file = Filename.concat project_dir "a.catala_en" in
      Out_channel.with_open_text file (fun oc ->
          output_string oc
            "# A\n\n\
             ```catala\n\
             declaration x content integer equals 1\n\
             ```\n");
      (* Start from somewhere else, as an editor may *)
      let elsewhere = fresh_dir "catala_lsp_cwd" in
      let cwd = Sys.getcwd () in
      Sys.chdir elsewhere;
      let _, project, _ =
        Fun.protect
          ~finally:(fun () -> Sys.chdir cwd)
          (fun () ->
            Projects.find_or_populate_project ~on_error:ignore
              (Doc_id.of_file file) Projects.empty)
      in
      let file_dir = File.dirname (File.make_absolute file) in
      if not (File.Set.mem file_dir project.Projects.project_include_dirs) then
        Tezt.Test.fail "%s is not among the include dirs [%s]" file_dir
          (String.concat "; "
             (File.Set.elements project.Projects.project_include_dirs));
      Lwt.return_unit);
  Tezt.Test.run ()
