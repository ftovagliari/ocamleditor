(*

  OCamlEditor
  Copyright (C) 2010-2014 Francesco Tovagliari

  This file is part of OCamlEditor.

  OCamlEditor is free software: you can redistribute it and/or modify
  it under the terms of the GNU General Public License as published by
  the Free Software Foundation, either version 3 of the License, or
  (at your option) any later version.

  OCamlEditor is distributed in the hope that it will be useful,
  but WITHOUT ANY WARRANTY; without even the implied warranty of
  MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
  GNU General Public License for more details.

  You should have received a copy of the GNU General Public License
  along with this program. If not, see <http://www.gnu.org/licenses/>.

*)

open Utils
open Printf
open Prj

module Log = Common.Log.Make(struct let prefix = "Project" end)
let _ =
  Log.set_print_timestamp true;
  Log.set_verbosity `INFO

exception Project_already_exists of string

exception Cannot_rename of string

let read_xml : (string -> t) ref = ref (fun _ -> failwith "read_xml")
let from_local_xml : (t -> unit) ref = ref (fun _ -> failwith "from_local_xml")
let write_json : (t -> string) ref = ref (fun _ -> failwith "write_json")
let read_json : (string -> t) ref = ref (fun _ -> failwith "read_json")
let from_local_json : (t -> unit) ref = ref (fun _ -> failwith "from_local_json")

module Path = struct

  let src p = p.local.root // default_dir_src
  let bak p = p.local.root // default_dir_bak
  let tmp p = p.local.root // default_dir_tmp
  let cache p = p.local.root // ".cache"
  let dot_oebuild p = p.local.root // default_dir_src // ".oebuild"

  let tmp_of_abs proj filename =
    match proj.Prj.in_source_path filename with
    | None -> None
    | Some rel_name -> Some (tmp proj, rel_name);;

  let abs_of_tmp [@deprecated ""] = fun proj filename ->
    match Utils.filename_relative (".." // default_dir_tmp) filename with
    | None -> filename
    | Some relname -> (src proj) // relname

  (** Returns the full filename of the project configuration file. *)
  let fullname proj = Filename.concat proj.local.root (proj.name ^ Prj.default_extension)
  let fullname_old proj = Filename.concat proj.local.root (proj.name ^ Prj.old_extension)

  (** Returns the full filename of the project local configuration file. *)
  let fullname_local proj = Filename.concat proj.local.root (proj.name ^ Prj.default_local_extension)
  let fullname_local_old proj = Filename.concat proj.local.root (proj.name ^ Prj.old_local_extension)

  let name fullname =
    let name = Filename.basename fullname in
    if Filename.check_suffix name Prj.default_extension then
      Filename.chop_suffix name Prj.default_extension
    else fullname

end

let apply_opam_switch switch =
  Opam.env ~switch
  |> List.iter (fun nv ->
      String.split_first ~sep:"=" nv
      |> Option.iter (fun (name, value) -> Unix.putenv name value))

let set_ocaml_env project switch =
  let switch = String.trim switch in
  project.local.opam_switch <- switch;
  let global = Opam.switch_show() in
  if switch <> "" &&  switch <> global then
    apply_opam_switch project.local.opam_switch;

  project.local.ocamllib <- Ocaml_config.ocamllib ();
  Ocaml_config.unset_ocamllib ();
  project.autocomp_compiler <- Ocaml_config.ocamlc ();
  let major, minor, _ = Opam.show_ocaml_version () |> Opam.parse_version in
  project.autocomp_dflags <-
    "-c" :: "-w" :: "+a-48-70" :: "-thread" :: "-bin-annot" ::
    (if major >= 5 && minor >= 2 then ["-bin-annot-occurrences"] else [])
    |> Array.of_list;
  Thread.create (fun () ->
      project.can_compile_native <-
        (Ocaml_config.can_compile_native ~ocaml_home:"" ()) <> None) () |> ignore;(* TODO ~ocaml_home:"" ? *)
;;

(** create *)
let create ~filename () =
  let root = Filename.dirname filename in
  let proj = {
    local = { root; ocamllib = ""; editor_view_state  = []; bookmarks = []; opam_switch = "" };
    encoding           = Some "UTF-8";
    name               = Path.name filename;
    modified           = true;
    author             = "";
    description        = "";
    version            = "1.0.0";
    targets            = [];
    executables        = [];
    autocomp_enabled   = true;
    autocomp_delay     = 1.0;
    autocomp_cflags    = "";
    autocomp_dflags    = [||]; (* set on switch change *)
    autocomp_compiler  = "";
    search_path        = [];
    in_source_path     = Utils.filename_relative (root // default_dir_src);
    source_paths       = (try File_util.readtree (root // default_dir_src) with Sys_error _ -> []);
    can_compile_native = true;
    build_script       = {
      Build_script.bs_filename = Build_script.default_filename;
      bs_targets               = [];
      bs_args                  = [];
      bs_commands              = [];
    };
    file_watcher = None;
  } in
  proj;;

(** get_includes*)
let get_includes =
  let re = Str.regexp "[ \t\r\n]+" in
  fun proj ->
    let includes = String.concat " " (List.map (fun t -> t.Target.includes) proj.targets) in
    let includes = Str.split re includes in
    ListExt.remove_dupl includes

(** get_search_path *)
let get_search_path proj =
  let package = String.concat "," (List.map (fun t -> t.Target.package) proj.targets) in
  let package = Str.split (Utils.regexp ",") package in
  let package = List.filter ((<>) "") package in
  let env =
    let switch = proj.local.opam_switch in
    if switch = "" || switch = Opam.switch_show () then None else (Some (Opam.env ~switch |> Array.of_list))
  in
  let package = List.flatten (List.map begin fun package ->
      ksprintf (Shell.get_command_output ?env) "ocamlfind query %s -r %s" package Shell.redirect_stderr
    end (ListExt.remove_dupl package)) in
  let package = ListExt.remove_dupl (List.filter ((<>) "") package) in
  let includes = ListExt.remove_dupl (get_includes proj) in
  package @ includes;;

(** get_search_path_i_format *)
let get_search_path_i_format proj =
  if proj.search_path = [] then "" else "-I " ^ (String.concat " -I " proj.search_path);;

(** get_search_path_local *)
let get_search_path_local proj =
  let paths = proj.search_path in
  (proj.local.root // default_dir_src) ::
  List.filter_map begin fun path ->
    if path.[0] = '+' then None
    else if not (Filename.is_relative path) then None
    else Some (proj.local.root // default_dir_src // path)
  end paths;;

(** Returns the {i load path} of the project: includes and [src]. *)
let get_load_path proj =
  let includes = proj.search_path in
  let includes = "+threads" :: includes in
  let ocamllib = proj.local.ocamllib in
  let paths = List.map begin fun inc ->
      if inc.[0] = '+' then (Filename.concat ocamllib (String.sub inc 1 (String.length inc - 1)))
      else inc
    end includes in
  ocamllib :: (List.filter ((<>) ocamllib) ((proj.local.root // default_dir_src) :: paths))

let write_json_file filename json_str =
  let json_str =  Yojson.Safe.prettify json_str in
  Out_channel.with_open_bin filename (fun oc -> Out_channel.output_string oc json_str)

module Index = struct
  let inotify = Inotify.create ()

  let mx_index = Mutex.create ()
  let pending_index_updates = ref []
  let index_worker_running = ref false

  let run_ocaml_index_update (proj : Prj.t) =
    let proj_sub_dirs =
      get_search_path_local proj
      |> List.map (Utils.filename_relative (Path.src proj))
      |> List.filter_map Fun.id
      |> List.filter ((<>)"")
      |> List.map (sprintf "%s/*.cmt")
      |> String.concat " "
    in
    let update_index = sprintf "ocaml-index *.cmt %s" proj_sub_dirs in
    (*Utils.crono ~label:update_index*) Sys.command update_index |> ignore

  let rec start_index_worker () =
    Async.create ~name:"update_ocaml_index" begin fun () ->
      let rec run_pending () =
        let proj =
          Mutex.protect mx_index begin fun () ->
            match !pending_index_updates with
            | [] ->
                index_worker_running := false;
                None
            | proj :: rest ->
                pending_index_updates := rest;
                Some proj
          end
        in
        match proj with
        | None -> ()
        | Some proj ->
            run_ocaml_index_update proj;
            run_pending ()
      in
      try run_pending () with ex ->
        let restart =
          Mutex.protect mx_index begin fun () ->
            index_worker_running := false;
            match !pending_index_updates with
            | [] -> false
            | _ ->
                index_worker_running := true;
                true
          end
        in
        if restart then start_index_worker ();
        raise ex
    end |> Async.start

  let update_ocaml_index (proj : Prj.t) =
    let start_worker =
      Mutex.protect mx_index begin fun () ->
        if not (List.exists (fun queued -> queued == proj) !pending_index_updates) then
          pending_index_updates := !pending_index_updates @ [proj];
        if !index_worker_running then false
        else begin
          index_worker_running := true;
          true
        end
      end
    in
    if start_worker then start_index_worker ()

  let mx_watcher = Mutex.create()
  let active_watchers = ref []

  let watcher_is_active proj token =
    Mutex.protect mx_watcher (fun () ->
        List.exists (fun (watched_proj, watched_token) ->
            watched_proj == proj && watched_token == token) !active_watchers)

  let start_watcher proj =
    Mutex.protect mx_watcher begin fun () ->
      match proj.file_watcher with
      | None ->
          let watch = Inotify.add_watch inotify (Path.src proj) [ Inotify.S_Move ] in
          proj.file_watcher <- Some watch;
          let watch_id = Inotify.int_of_watch watch in
          let token = ref () in
          active_watchers := (proj, token) :: !active_watchers;
          Thread.create begin fun () ->
            let thid = Thread.id (Thread.self ()) in
            try
              Printf.printf "Project %s STARTED file watcher loop %d.\n%!" proj.Prj.name thid;
              while true do
                Thread.delay 0.1;
                let events = Inotify.read inotify in
                if not (watcher_is_active proj token) then raise Exit;
                let need_update_index =
                  events
                  |> List.exists begin fun (event_watch, _, _, name) ->
                    Inotify.int_of_watch event_watch = watch_id &&
                    (Option.value name ~default:"" |> Filename.check_suffix ".cmt")
                  end
                in
                if need_update_index then update_ocaml_index proj;
              done;
              Printf.printf "Project %s STOPPED file watcher loop %d.\n%!" proj.Prj.name thid;
            with
            | Exit ->
                Printf.printf "Project %s EXITED file watcher loop %d.\n%!" proj.Prj.name thid;
            | ex ->
                Printf.eprintf "File \"project.ml\": %s\n%s\n%!" (Printexc.to_string ex) (Printexc.get_backtrace());
          end () |> ignore;
      | _ ->
          Printf.eprintf "Already watching...\n%!";
    end

  let stop_watcher proj =
    Mutex.protect mx_watcher begin fun () ->
      proj.Prj.file_watcher |> Option.iter (Inotify.rm_watch inotify);
      proj.Prj.file_watcher <- None;
      active_watchers :=
        List.filter (fun (watched_proj, _) -> watched_proj != proj) !active_watchers;
    end
end

let save_dot_merlin proj =
  let filename = proj.local.root // ".merlin" in
  let ochan = open_out_bin filename in
  let finally () = close_out_noerr ochan in
  try
    let packages =
      proj.targets
      |> List.map (fun tg -> Str.split (Str.regexp ",") tg.Target.package)
      |> List.flatten
      |> Utils.ListExt.remove_dupl
      |> String.concat " "
    in
    [
      sprintf "S %s" default_dir_src;
      sprintf "S %s/**" default_dir_src;
      sprintf "B %s" default_dir_src;
      sprintf "B %s/**" default_dir_src;
      sprintf "PKG %s" packages;
    ]
    |> String.concat "\n"
    |> output_string ochan;
    finally()
  with ex ->
    finally();
    raise ex

let load filename =
  let proj =
    if Sys.file_exists filename then
      try !read_json filename
      with _ -> !read_xml filename
    else
      !read_xml filename
  in
  (* Try loading local data from JSON or XML (fallback). *)
  begin try !from_local_json proj with _ ->
    (try !from_local_xml proj with _ -> ())
  end;
  (*  *)
  proj.local.root <- Filename.dirname filename;
  (*  *)
  if not (Sys.file_exists (proj.local.root // default_dir_tmp)) then (Unix.mkdir (proj.local.root // default_dir_tmp) 0o777);
  (*  *)
  proj.local.editor_view_state <-
    proj.local.editor_view_state
    |> List.map begin fun (filename, scroll_offset, offset, active) ->
      (if Filename.is_implicit filename then proj.local.root // default_dir_src // filename else filename),
      scroll_offset, offset, active
    end;
  (*  *)
  proj.search_path <- get_search_path proj;
  (* Delete obsolete bookmarks *)
  proj.local.bookmarks <- proj.local.bookmarks |> List.filter (fun bm -> bm.Oe.bm_num <= Oe_config.bookmark_limit);
  save_dot_merlin proj;
  Index.start_watcher proj;
  proj;;

let unload proj =
  Index.stop_watcher proj

(* Convert current project state to ATD project_local value *)
let project_local_of_proj proj =
  let bookmarks =
    List.map begin fun bm ->
      let offset = Bookmark.map bm begin
          function
          | `ITER iter -> GtkText.Iter.get_offset iter
          | `OFFSET offset -> offset
        end in
      (bm.Oe.bm_filename, bm.Oe.bm_num, offset)
    end proj.local.bookmarks
  in
  { Project_t.editor_view_state = proj.local.editor_view_state; bookmarks; opam_switch = proj.local.opam_switch }

let save_local_status ~editor proj =
  let editor_view_state =
    let active_page = editor#get_page `ACTIVE in
    editor#pages
    |> List.filter_map (fun page -> match page#file with Some file -> Some (page, file) | _ -> None)
    |> List.map begin fun (page, file) ->
      let is_active =
        active_page <> None &&
        page#get_filename = (Option.get active_page)#get_filename
      in
      if page#load_complete then begin
        let scroll_top = page#view#get_scroll_top () in
        file, 0, (page#buffer#get_iter `INSERT)#offset, is_active
      end else
        file, 0, page#initial_offset, is_active
    end
    |> List.map begin fun (file, scroll_offset, offset, is_active) ->
      begin
        (* Normalizes the file path based on project membership.
           - If inside the project: returns the absolute source path.
           - If outside: cleans and keeps implicit/relative paths in Unix format,
             or leaves absolute paths unchanged. *)
        match proj.in_source_path file#filename with
        | None when Filename.is_implicit file#filename -> filename_unix_implicit file#filename
        | None -> file#filename
        | Some rel when Filename.is_implicit rel -> proj.local.root // default_dir_src // rel
        | Some rel -> rel
      end, scroll_offset, offset, is_active
    end;
  in
  proj.local.editor_view_state <- editor_view_state;
  let filename = Path.fullname_local proj in
  let old_filename = Path.fullname_local_old proj in
  if Sys.file_exists old_filename then Sys.remove old_filename;
  let project_local = project_local_of_proj proj in
  Project_j.string_of_project_local project_local |> write_json_file filename;;

(** save. Creates [home], [home/src], [home/bak], [home/tmp] if not existing. *)
let save ?editor proj =
  try
    if not (Sys.file_exists proj.local.root) then (Unix.mkdir proj.local.root 0o777);
    if not (Sys.file_exists (proj.local.root // default_dir_src)) then (Unix.mkdir (proj.local.root // default_dir_src) 0o777);
    if not (Sys.file_exists (proj.local.root // default_dir_bak)) then (Unix.mkdir (proj.local.root // default_dir_bak) 0o777);
    if not (Sys.file_exists (proj.local.root // default_dir_tmp)) then (Unix.mkdir (proj.local.root // default_dir_tmp) 0o777);
    proj.modified <- false;
    (* output tools *)
    Project_tools.write proj;
    save_dot_merlin proj;
    (* Save project file and local status *)
    let filename = Path.fullname proj in
    let old_filename = Path.fullname_old proj in
    if Sys.file_exists old_filename then Sys.remove old_filename;
    write_json_file filename (!write_json proj);
    editor |> Option.iter (fun editor -> save_local_status ~editor proj);
  with Unix.Unix_error (err, _, _) -> print_endline (Unix.error_message err);;

module File = struct

  (** backup_file *)
  let backup project (file : Editor_file.file) =
    let src = (project.local.root // default_dir_src) in
    if starts_with src file#filename then begin
      let rel = match Utils.filename_relative src file#filename with
        | None -> assert false | Some x -> Filename.dirname x in
      let move_to = project.local.root // default_dir_bak // rel in
      ignore (file#backup ~move_to ())
    end else print_endline ("Cannot create backup copy of \""^(Filename.quote file#filename)^"\".")

  (** rename_file. Updates project file on disk. Raise [Cannot_rename "..."] if [file] is read-only or
      the project file is read-only. *)
  let rename proj file new_name =
    let filename = Path.fullname proj in
    let is_writeable = File_util.is_writeable filename in
    if not is_writeable then (raise (Cannot_rename "Cannot rename: project file is read-only."))
    else if not file#is_writeable then (raise (Cannot_rename "Cannot rename: file is read-only."))
    else (file#rename new_name)

end

module Bookmark = struct

  let remove proj num =
    proj.local.bookmarks <- List.filter (fun x -> x.Oe.bm_num <> num) proj.local.bookmarks;;

  let set proj bookmark =
    begin
      match Bookmark.find proj.local.bookmarks bookmark.Oe.bm_num with
      | Some bookmark ->
          Bookmark.remove bookmark;
          remove proj bookmark.Oe.bm_num;
      | _ -> ()
    end;
    proj.local.bookmarks <- bookmark :: proj.local.bookmarks

  let find proj filename buffer iter =
    List.find_opt begin fun bm ->
      if bm.Oe.bm_filename = filename then begin
        let mark = Bookmark.offset_to_mark buffer bm in
        iter#line = (buffer#get_iter (`MARK mark))#line
      end else false
    end proj.local.bookmarks;;

  let get_actual_maximum project =
    List.fold_left (fun acc bm -> max acc bm.Oe.bm_num) 0 project.bookmarks;;
end

(** Returns the names of the libraries of all targets. *)
let get_libraries proj =
  let libs = String.concat " " (List.map (fun t -> t.Target.libs) proj.targets) in
  Utils.ListExt.remove_dupl (Utils.split "[ \r\n\t]+" libs)

(** default_target *)
let default_target project =
  try Some (List.find (fun x -> x.Target.default) project.targets) with Not_found -> None

(** refresh *)
let refresh proj =
  let np =
    let filename = Path.fullname proj in
    try !read_json filename
    with _ -> !read_xml filename
  in
  proj.local.root <- np.local.root;
  proj.encoding <- np.encoding;
  proj.author <- np.author;
  proj.description <- np.description;
  proj.version <- np.version;
  proj.in_source_path <- Utils.filename_relative (np.local.root // default_dir_src);
  proj.source_paths <- (try File_util.readtree (np.local.root // default_dir_src) with Sys_error _ -> [])

(** clear_cache *)
let clear_cache proj =
  (* Remove the compile timestamps cache *)
  let dot_oebuild = Path.dot_oebuild proj in
  if Sys.file_exists dot_oebuild then begin
    Sys.remove dot_oebuild;
    printf "File removed %s...\n%!" dot_oebuild;
  end;
  let rmr = "rm -fr" in
  let dir = Path.cache proj in
  let files = Sys.readdir dir in
  Array.iter begin fun x ->
    let filename = dir // x in
    if Sys.file_exists filename then begin
      Sys.remove filename;
      printf "File removed %s...\n%!" filename;
    end
  end files;
  let cmd = sprintf "%s \"%s\"\\*" rmr (Path.tmp proj) in
  Log.println `TRACE "%s\n%!" cmd;
  Sys.command cmd;;

let clean_tmp proj =
  let path = Path.tmp proj in
  Array.iter begin fun filename ->
    try Sys.remove (path // filename)
    with _ -> ()
  end (Sys.readdir path)
