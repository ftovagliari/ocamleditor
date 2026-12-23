open Printf
open Merlin_t
open Utils
open Fuzzy_search

module Log = Common.Log.Make(struct let prefix = "NAMEDB" end)
let _ =
  Log.set_print_timestamp true;
  Log.set_verbosity `WARN

type mod_entry = {
  filename : string;
  modname : string;
  mutable timestamp : float;
  mutable values : Merlin_t.entry list;
}

type entry_indexed = {
  name_lower : string;
  mask : int;
  data : Merlin_t.entry;
}

type index = { i_entries : entry_indexed array; i_trigrams : Trigram.index }

type db = {
  mutable table : mod_entry list;
  mutable index : index;
}

let mx_name_db = Mutex.create()
let mx_count_threads = Mutex.create()

let count db = db.table |> List.fold_left (fun sum x -> sum + List.length x.values) 0
let count_merlin_threads = ref 0

let event_database_initialized = Manual_reset_event.create None

let database : db option ref = ref None

let get_project_source_filenames project =
  File_util.readtree (Project.Path.src project)
  |> List.map (fun dir ->
      File_util.ls ~dir ~pattern:"*.ml" |> List.map (Filename.concat dir))
  |> List.concat

module FS = Fuzzy_search.Make(Fuzzy_search.Letter)

let bit = function
  | 'a'..'z' as c -> 1 lsl (Char.code c - 97)
  | 'A'..'Z' as c -> 1 lsl (Char.code c - 65)
  | '0'..'9' as c -> 1 lsl (26 + Char.code c - 48)
  | '_'  -> 1 lsl 36
  | '\'' -> 1 lsl 37
  | '.'  -> 1 lsl 38
  | _    -> 0

let mask_of_string = String.fold_left (fun m c -> m lor bit c) 0

let popcount =
  let rec go acc n = if n = 0 then acc else go (acc + 1) (n land (n - 1)) in
  go 0

let candidates (index : Trigram.index) pattern_lower =
  let len = String.length pattern_lower in
  let counts = Hashtbl.create 128 in
  let seen = Hashtbl.create len in
  let unique_tris = ref 0 in
  for i = 0 to len - 3 do
    let key = Trigram.encode pattern_lower i in
    if not (Hashtbl.mem seen key) then begin
      Hashtbl.add seen key ();
      incr unique_tris;
      match Hashtbl.find_opt index key with
      | None -> ()
      | Some docs ->
          docs
          |> List.iter begin fun entry_id ->
            let count =
              match Hashtbl.find_opt counts entry_id with
              | None -> 0
              | Some n -> n
            in
            Hashtbl.replace counts entry_id (count + 1)
          end
    end
  done;
  !unique_tris,
  Hashtbl.fold (fun entry_id count acc -> (entry_id, count) :: acc) counts []

let filter ?(strict_mask=false) ~min_path_len pattern db =
  let min_score = if strict_mask then 0.80 else 0.60 in
  let pattern_lower = String.lowercase_ascii pattern in
  let lp = String.length pattern_lower in
  if lp < min_path_len then []
  else
    let index = db.index in
    let unique_tris, cands = candidates index.i_trigrams pattern_lower in
    (* Limite inferiore sound su L derivato da min_score = 0.60 *)
    let l_min =
      max min_path_len
        (int_of_float
           (ceil ((min_score *. float (lp + 4) -. 3.) /. (1. +. 1. /. float lp))))
    in
    let min_tri =
      min unique_tris ((l_min + min_path_len - 1) / min_path_len)
    in
    let pm = mask_of_string pattern_lower in
    let pop_pm = popcount pm in
    let t = max 0 (pop_pm - (lp - l_min)) in
    let ok_stage2 =
      if strict_mask then
        (* Stadio 2 stretto: nessun popcount, taglia molto ma scarta typo con char extra *)
        fun e ->
          String.length e.name_lower >= l_min
          && (e.mask land pm = pm)
      else
        (* Stadio 2 sound: zero falsi negativi rispetto a FS.compare ~min_score:0.60 *)
        fun e ->
          String.length e.name_lower >= l_min
          && (t = 0 || popcount (e.mask land pm) >= t)
    in
    let compare (a, b) = FS.compare ~min_score ~min_path_len (GreedyFlat min_path_len) a b in
    let n_tri = ref 0 in
    let n_mask = ref 0 in
    let results =
      cands
      |> List.filter_map begin fun (i, hit_count) ->
        if hit_count < min_tri then None
        else begin
          incr n_tri;
          let entry = index.i_entries.(i) in
          if not (ok_stage2 entry) then None
          else begin
            incr n_mask;
            compare (pattern, entry.data.name)
            |> Option.map (fun r -> r.FS.score, entry.data, r.FS.marked_string)
          end
        end
      end
      |> List.sort (fun (a, _, _) (b, _, _) -> Stdlib.compare b a)
    in
    Log.println `DEBUG "COUNT %s: cands=%d/%d tri>=%d:%d mask:%d match:%d (l_min=%d t=%d)"
      pattern (List.length cands) (Array.length db.index.i_entries) min_tri !n_tri !n_mask (List.length results) l_min t;
    results

let normalize_stdlib_name modname =
  if String.starts_with ~prefix:"Stdlib." modname
  then Str.string_after modname 7
  else modname

let rec add_outline db entry modname outline =
  let name = normalize_stdlib_name modname in
  let temp = ref [ { kind = "Module"; name; desc = ""; info = "" } ] in
  outline
  |> List.iter begin fun item ->
    let name = modname ^ "." ^ item.ol_name in
    if item.ol_kind = "Module" then begin
      let value = { kind = item.ol_kind; name = item.ol_name; desc = ""; info = "" } in
      temp := value :: !temp;
      add_outline db entry name item.ol_children;
      add_outline db entry item.ol_name item.ol_children;
    end else begin
      let value = { kind = item.ol_kind; name; desc = ""; info = "" } in
      temp := value :: !temp
    end
  end;
  Mutex.protect mx_name_db (fun () -> entry.values <- List.rev_append !temp entry.values)

let max_merlin_processes = 8
let merlin_process = Semaphore.Counting.make max_merlin_processes

let rec add_compl db modname compl =
  let name = normalize_stdlib_name modname in
  let entry = { filename=""; modname=name; timestamp=0.0; values=[] } in
  entry.values <- { name; kind = "Module"; desc = ""; info = "" } :: entry.values;
  let name_prefix = if name = "Stdlib" then "" else name ^ "." in
  compl
  |> List.iter begin fun (item : Merlin_j.entry) ->
    if item.kind = "Module" then
      complete_prefix db (sprintf "%s.%s" modname item.name);
    let name = name_prefix ^ item.name in
    entry.values <- {
      name;
      kind = item.kind;
      desc = item.desc;
      info = item.Merlin_t.info;
    } :: entry.values
  end;
  entry

and complete_prefix db modname =
  let finally ?ex () =
    Mutex.protect mx_count_threads (fun () -> decr count_merlin_threads);
    ex |> Option.iter (fun ex -> Log.println `ERROR "%s" (Printexc.to_string ex));
    if !count_merlin_threads <= 0 then begin
      Manual_reset_event.set event_database_initialized (Some true)
    end
  in
  try
    Mutex.protect mx_count_threads (fun () -> incr count_merlin_threads);
    Semaphore.Counting.acquire merlin_process;
    Merlin.complete_prefix ~position:(1,1) ~prefix:(modname ^ ".") ~doc:true ~types:true ~filename:"dummy" ~buffer:""
    |> Async.start_with_continuation ~name:(sprintf "%s-compl-%s" __MODULE__ modname) begin function
    | Merlin.Ok compl ->
        begin
          try
            Semaphore.Counting.release merlin_process;
            let mod_entry = add_compl db modname compl.entries in
            Mutex.protect mx_name_db begin fun () ->
              mod_entry.timestamp <- Unix.gettimeofday();
              db.table <- mod_entry :: db.table;
            end;
            finally()
          with ex -> finally ~ex ()
        end
    | Merlin.Error _ | Merlin.Failure _ -> finally()
    end
  with ex -> finally ~ex ()

let create_index (db : db) =
  let size = count db in
  let builder = Trigram.create_builder ~size () in
  let (i_entries : entry_indexed array) =
    db.table
    |> List.map begin fun mod_entry ->
      mod_entry.values
      |> List.map begin fun (entry : Merlin_t.entry) -> {
          name_lower = String.lowercase_ascii entry.Merlin_t.name;
          mask = mask_of_string entry.Merlin_t.name;
          data = entry;
        } end
      |> Array.of_list
    end
    |> Array.concat
  in
  i_entries |> Array.iteri (fun i e -> Trigram.add builder i e.name_lower);
  db.index <- { i_entries; i_trigrams = Trigram.finish builder }

let update ?(is_init=false) db filename =
  if is_init then Thread.delay 0.075
  else
    Mutex.protect mx_name_db (fun () ->
        db.table <- db.table |> List.filter (fun me -> me.filename <> filename));
  if Sys.file_exists filename then begin
    let modname =
      filename |> Filename.basename |> Filename.remove_extension |> String.capitalize_ascii in
    let mod_entry = { filename; modname; timestamp=Unix.gettimeofday(); values=[] } in
    Mutex.protect mx_name_db (fun () -> db.table <- mod_entry :: db.table);
    Merlin.outline
      ~filename
      ~buffer:(File_util.read filename |> Buffer.contents)
    |> Async.start_with_continuation ~name:(sprintf "%s-outline-%s" __MODULE__ modname) begin function
    | Merlin.Ok outline ->
        add_outline db mod_entry modname outline;
        Mutex.protect mx_name_db (fun () -> mod_entry.timestamp <- Unix.gettimeofday());
    | Merlin.Failure _ | Merlin.Error _ -> ()
    end;
  end

let init ?(cont=ignore) project =
  let time_start = Unix.gettimeofday() in
  let db = {
    table = [];
    index = { i_entries = [||]; i_trigrams = Trigram.finish (Trigram.create_builder ~size:0 ()) };
  } in
  database := Some db;
  get_project_source_filenames project |> List.iter (update ~is_init:true db);
  Async.create ~name:(sprintf "%s-wait-event-finished" __MODULE__) begin fun () ->
    Manual_reset_event.wait event_database_initialized |> ignore;
    Log.println `DEBUG "init complete (%d entries, %.0fs)" (count db) (Unix.gettimeofday() -. time_start);
    create_index db;
    cont db
  end |> Async.start;
  Merlin.list_modules ()
  |> Async.start_with_continuation ~name:(sprintf "%s-modules" __MODULE__) begin fun x ->
    begin
      match x with
      | Merlin.Ok modules ->
          "Str" :: "Unix" :: "Thread" :: "Stdlib" :: modules
          |> List.iter begin fun modname ->
            match List.find_opt (fun me -> me.modname = modname) db.table with
            | None -> complete_prefix db modname
            | _ -> ()
          end
      | Merlin.Failure msg | Merlin.Error msg ->
          Log.println `ERROR "%s" msg
    end
  end

let update_all ?(cont=ignore) project =
  match !database with
  | Some db ->
      Async.create ~name:__FUNCTION__ begin fun () ->
        let need_index = ref false in
        get_project_source_filenames project
        |> List.iter begin fun filename ->
          match db.table |> List.find_opt (fun x -> x.filename = filename) with
          | Some dbf when (Unix.stat filename).Unix.st_mtime <= dbf.timestamp -> ()
          | _ ->
              update db filename;
              need_index := true;
        end;
        if !need_index then create_index db;
        cont db;
      end |> Async.start;
  | _ ->
      let message = "Loading completion..." in
      Activity.add Activity.Other message;
      project |> init ~cont:begin fun db ->
        Activity.remove message;
        cont db
      end;
      Activity.wrap ~delay:750 Activity.Other ignore ()

module Cache = struct

  let create_filename ?(dump=false) project =
    let cache_dir = Project.Path.cache project in
    Utils.mkdir_p cache_dir;
    cache_dir // (sprintf "names.2%s" (if dump then ".dump" else ""));;

  let dump project =
    match !database with
    | Some db ->
        Mutex.protect mx_name_db begin fun () ->
          let filename = create_filename ~dump:true project in
          let chan = open_out_bin filename in
          let finally () = close_out chan in
          try
            let count_mod = ref 0 in
            let count_val = ref 0 in
            db.table
            |> List.sort compare
            |> List.iter begin fun (entry : mod_entry) ->
              Printf.fprintf chan "%s (%s)\n%!" entry.modname (if entry.filename <> "" then entry.filename else "N/A");
              incr count_mod;
              entry.values
              |> List.iter begin fun (value : Merlin_t.entry) ->
                incr count_val;
                Printf.fprintf chan "  %s %s : %s\n%!" value.kind value.name value.desc;
              end;
              Printf.fprintf chan "\n%!";
            end;
            finally();
            Log.println `DEBUG "database dumped, %d modules, %d values, %d merlin threads running. See file %s"
              !count_mod !count_val !count_merlin_threads filename;
          with ex ->
            finally();
            raise ex
        end;
    | _ -> ();;

  let reset ~project =
    let name = sprintf "Loading names..." in
    Log.println `DEBUG "%s -- %s" __FUNCTION__ name;
    Async.create ~name:(sprintf "%s-init" __MODULE__) begin fun () ->
      GtkThread.async (Activity.add Activity.Symbol) name;
      init project ~cont:(fun _ -> GtkThread.async Activity.remove name)
    end
    |> Async.start;;

  let save ~project =
    match !database with
    | Some db ->
        Mutex.protect mx_name_db begin fun () ->
          let filename = create_filename project in
          let chan = open_out_bin filename in
          let finally () = close_out chan in
          try
            let cache = Oe.Dump (Oe.magic, db.table) in
            output_value chan cache;
            Log.println `DEBUG "Saved %d entries to %s" (count db) filename;
            finally();
          with ex -> begin
              finally();
              raise ex
            end
        end;
    | _ -> ();;

  let load ~project =
    let filename = create_filename project in
    if Sys.file_exists filename then begin
      Mutex.protect mx_name_db begin fun () ->
        let chan = open_in_bin filename in
        let finally () = close_in chan in
        try
          let (table : mod_entry list) = Oe.open_dump (input_value chan) in
          let db = { table = table; index = { i_entries = [||]; i_trigrams = Trigram.finish (Trigram.create_builder ~size:0 ()) } } in
          create_index db;
          database := Some db;
          Log.println `DEBUG "Loaded %d entries from %s" (count db) filename;
          finally();
        with
        | Oe.Bad_magic_number ->
            finally();
            reset ~project
        | ex ->
            finally();
            raise ex
      end
    end else (reset ~project);;

end
