open Printf

let (//) = Filename.concat

type t = {
  id : int;
  name : string;
  description : string;
  apply : Prj.t -> unit;
  files : (string * string) list
}

let all =
  let lib = "lib" in
  let exe = "exe" in
  let library = "library" in
  let program = "program" in
  [
    { id = 0;
      name = "Basic Executable";
      description = "Creates a project containing a single executable target and a main.ml source file.";
      apply = begin fun proj ->
        let tg = Target.create ~id:0 ~name:program in
        let open! Target in
        tg.target_type <- Executable;
        tg.package <- "unix";
        tg.default <- true;
        tg.files <- program ^ ".ml";
        tg.outname <- program ^ ".exe";
        tg.byt <- true;
        tg.dontaddopt <- true;
        let rc = Rconf.create ~id:0 ~name:program ~target_id:0 in
        rc.Rconf.default <- true;
        rc.Rconf.build_task <- `COMPILE;
        proj.Prj.targets <- [ tg ];
        proj.Prj.executables <- [ rc ];
      end;
      files = [
        program^".ml", {|let name = try Unix.getenv "USER" with Not_found -> "world";;

let _ = Printf.printf "Hello, %s!\n%!" name;;
|}
      ]
    };
    { id = 1;
      name = "Basic Library";
      description = "Creates a library project with a single source module and interface file.";
      apply = begin fun proj ->
        let tg = Target.create ~id:1 ~name:library in
        let open! Target in
        tg.target_type <- Library;
        tg.default <- true;
        tg.files <- library^".ml";
        tg.outname <- library;
        tg.byt <- true;
        proj.Prj.targets <- [ tg ];
      end;
      files = [
        library^".ml", {|let value = "Hello, world!"|};
        library^".mli", {|val value : string|};
      ]
    };
    { id = 2;
      name = "Executable and library";
      description = "Creates an executable and a library together in the same src/ directory.";
      apply = begin fun proj ->
        let tg_lib = Target.create ~id:0 ~name:library in
        let open! Target in
        tg_lib.target_type <- Library;
        tg_lib.default <- false;
        tg_lib.files <- library^ ".ml";
        tg_lib.outname <- library;
        tg_lib.byt <- true;
        let tg_exe = Target.create ~id:1 ~name:program in
        let open! Target in
        tg_exe.target_type <- Executable;
        tg_exe.package <- "unix";
        tg_exe.default <- true;
        tg_exe.files <- program^".ml";
        tg_exe.outname <- program^".exe";
        tg_exe.byt <- true;
        tg_exe.dontaddopt <- true;
        let rc = Rconf.create ~id:0 ~name:program ~target_id:1 in
        rc.Rconf.default <- true;
        rc.Rconf.build_task <- `COMPILE;
        proj.Prj.targets <- [ tg_lib; tg_exe ];
        proj.Prj.executables <- [ rc ];
      end;
      files = [
        library^".ml", {|let value = "Hello, world!"|};
        library^".mli", {|val value : string|};
        program^".ml", {|let name = try Unix.getenv "USER" with Not_found -> "world";;

let _ = Printf.printf "Hello, %s!\n%!" name;;
|}
      ]
    };
    { id = 3;
      name = "Executable with Separate Library";
      description = sprintf "Creates an executable in src/ and a separate library module in src/%s/." lib;
      apply = begin fun proj ->
        let tg_lib = Target.create ~id:0 ~name:library in
        let open! Target in
        tg_lib.target_type <- Library;
        tg_lib.default <- false;
        tg_lib.includes <- "+unix " ^ lib;
        tg_lib.files <- lib // library ^ ".ml";
        tg_lib.outname <- library;
        tg_lib.byt <- true;
        let tg_exe = Target.create ~id:1 ~name:program in
        tg_exe.target_type <- Executable;
        tg_exe.dependencies <- [0];
        tg_exe.package <- "unix";
        tg_exe.default <- true;
        tg_exe.files <- program ^ ".ml";
        tg_exe.includes <- lib;
        tg_exe.libs <- library;
        tg_exe.outname <- program ^ ".exe";
        tg_exe.byt <- true;
        tg_exe.dontaddopt <- true;
        let rc = Rconf.create ~id:0 ~name:program ~target_id:1 in
        rc.Rconf.default <- true;
        rc.Rconf.build_task <- `COMPILE;
        proj.Prj.targets <- [ tg_lib; tg_exe ];
        proj.Prj.executables <- [ rc ];
      end;
      files = [
        (lib // library ^ ".ml"), {|let name = try Unix.getenv "USER" with Not_found -> "world"|};
        (lib // library ^ ".mli"), {|val name : string|};
        (program ^ ".ml"), {|
let _ =
  Printf.printf "Hello, %s!\n%!" Library.name
;;
|}
      ]
    };
    { id = 4;
      name = "Executable and Library in Separate Folders";
      description = sprintf "Creates an executable in src/%s/ and a separate library module in src/%s/." exe lib;
      apply = begin fun proj ->
        let tg_lib = Target.create ~id:0 ~name:library in
        let open! Target in
        tg_lib.target_type <- Library;
        tg_lib.default <- false;
        tg_lib.includes <- "+unix " ^ lib;
        tg_lib.files <- lib // library ^ ".ml";
        tg_lib.outname <- library;
        tg_lib.byt <- true;
        let tg_exe = Target.create ~id:1 ~name:program in
        tg_exe.target_type <- Executable;
        tg_exe.dependencies <- [0];
        tg_exe.package <- "unix";
        tg_exe.default <- true;
        tg_exe.files <- exe // program ^ ".ml";
        tg_exe.includes <- lib;
        tg_exe.libs <- library;
        tg_exe.outname <- exe // program ^ ".exe";
        tg_exe.byt <- true;
        tg_exe.dontaddopt <- true;
        let rc = Rconf.create ~id:0 ~name:program ~target_id:1 in
        rc.Rconf.default <- true;
        rc.Rconf.build_task <- `COMPILE;
        proj.Prj.targets <- [ tg_lib; tg_exe ];
        proj.Prj.executables <- [ rc ];
      end;
      files = [
        (lib // library ^ ".ml"), {|let name = try Unix.getenv "USER" with Not_found -> "world"|};
        (lib // library ^ ".mli"), {|val name : string|};
        (exe // program ^ ".ml"), {|
let _ =
  Printf.printf "Hello, %s!\n%!" Library.name
;;
|}
      ]
    };
  ]

let apply project template = template.apply project

let write_files project template =
  let src = Project.Path.src project in
  template.files
  |> List.iter begin fun (name, text) ->
    let filename = src // name in
    Utils.mkdir_p (Filename.dirname filename);
    if not (Sys.file_exists filename) then File_util.write ~filename ~text
  end;
  let filename = (project.Prj.local.Prj.root) // "dune-project" in
  let text = (sprintf ({|(lang dune 3.20)
(name %s)
|}) (project.Prj.name |> Project_dune.sanitize)) in
  if not (Sys.file_exists filename) then File_util.write ~filename ~text;






