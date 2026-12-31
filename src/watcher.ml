open Printf

module Log = Common.Log.Make(struct let prefix = "WATCHER" end)
let _ =
  Log.set_print_timestamp true;
  Log.set_verbosity `ERROR

let mx_watcher = Mutex.create ()

type t = {
  gen : int;
  fd : Unix.file_descr;
  wd : Inotify.watch;
  pipe : Unix.file_descr * Unix.file_descr;
  mutable active : bool;
  mutable closed : bool;
}

let next_gen =
  let c = Atomic.make 0 in
  fun () -> Atomic.fetch_and_add c 1

let dump_events watcher events =
  Log.println `DEBUG "[inotify %s] %d events:" (sprintf "gen-%d" watcher.gen) (List.length events);
  List.iteri begin fun i (watch, kinds, cookie, name_opt) ->
    let wd = Inotify.int_of_watch watch in
    let evs_str = String.concat "|" (List.map Inotify.string_of_event_kind kinds) in
    let name_str = match name_opt with Some n -> Printf.sprintf "%S" n | None -> "None" in
    Log.println `DEBUG "  [%d] wd=%d cookie=%ld name=%s evs=[%s]" i wd cookie name_str evs_str
  end events

let make_debouncer ~delay ~callback =
  let mx = Mutex.create () in
  let running = ref false in
  let pending = ref false in
  let last_ev = ref 0.0 in
  let rec worker () =
    let wait_for =
      Mutex.protect mx begin fun () ->
        let now = Unix.gettimeofday () in
        let target = !last_ev +. delay in
        if target > now then Some (target -. now)
        else if !pending then begin
          pending := false;
          running := true;
          None
        end else begin
          running := false;
          None
        end
      end
    in
    match wait_for with
    | Some dt ->
        Thread.delay dt;
        worker ()
    | None ->
        if Mutex.protect mx (fun () -> !running) then begin
          (try callback () with _ -> ());
          Mutex.protect mx (fun () -> running := false);
          worker ()
        end
  in
  fun () ->
    let start_worker =
      Mutex.protect mx begin fun () ->
        last_ev := Unix.gettimeofday ();
        pending := true;
        if not !running then begin
          running := true;
          true
        end else false
      end
    in
    if start_worker then
      Async.create ~name:"watcher-debounce" worker |> Async.start

let add ~path ~callback ?(name="") () =
  let inotify = Inotify.create () in
  let current_gen = next_gen () in
  let (pipe_r, pipe_w) as pipe = Unix.pipe () in
  Unix.set_nonblock pipe_r;
  Unix.set_nonblock pipe_w;
  let watcher = {
    gen = current_gen;
    fd = inotify;
    wd = Inotify.add_watch inotify path [ Inotify.S_Move ];
    pipe;
    active = true;
    closed = false;
  } in
  Async.create ~name begin fun () ->
    Fun.protect begin fun () ->
      let wd_num = Inotify.int_of_watch watcher.wd in
      try
        let last_events = ref [] in
        let mx_events = Mutex.create () in
        let trigger_callback =
          make_debouncer ~delay:0.5 ~callback:begin fun () ->
            let evs = Mutex.protect mx_events begin fun () ->
                let e = !last_events in
                last_events := [];
                e
              end in
            if evs <> [] && Mutex.protect mx_watcher (fun () -> watcher.active) then
              callback evs
          end
        in
        Log.println `DEBUG "START (gen-%d/%d)." watcher.gen wd_num;
        while Mutex.protect mx_watcher (fun () -> watcher.active) do
          match Unix.select [inotify; pipe_r] [] [] (-1.0) with
          | ready_r, _, _ when List.mem pipe_r ready_r || not (Mutex.protect mx_watcher (fun () -> watcher.active)) ->
              Log.println `DEBUG "CLOSING (gen-%d/%d)." watcher.gen wd_num;
              raise Exit
          | _ ->
              let events = Inotify.read inotify in
              if Mutex.protect mx_watcher (fun () -> watcher.active) then begin
                if !Log.verbosity <= `DEBUG then dump_events watcher events;
                Mutex.protect mx_events (fun () -> last_events := !last_events @ events);
                trigger_callback ();
              end
        done;
        Log.println `DEBUG "EXIT %s (gen-%d/%d)." name watcher.gen wd_num;
      with
      | (Unix.Unix_error ((Unix.EBADF | Unix.EINTR), _, _)) as ex ->
          Log.println `DEBUG "EXIT (%s) %s (gen-%d/%d)." (Printexc.to_string ex) name watcher.gen wd_num;
      | Exit ->
          Log.println `DEBUG "EXIT (Exit) %s (gen-%d/%d)." name watcher.gen wd_num;
      | ex ->
          Log.println `ERROR "%s - %s (gen-%d/%d)." (Printexc.to_string ex) name watcher.gen wd_num;
    end ~finally:begin fun () ->
      Mutex.protect mx_watcher begin fun () ->
        if not watcher.closed then begin
          (try Unix.close watcher.fd with Unix.Unix_error (Unix.EBADF, _, _) -> ());
          (try Unix.close (fst watcher.pipe) with Unix.Unix_error (Unix.EBADF, _, _) -> ());
          (try Unix.close (snd watcher.pipe) with Unix.Unix_error (Unix.EBADF, _, _) -> ());
          watcher.closed <- true
        end
      end
    end
  end
  |> Async.start;
  watcher

let remove watcher =
  Mutex.protect mx_watcher begin fun () ->
    if watcher.active then begin
      watcher.active <- false;
      Unix.write (snd watcher.pipe) (Bytes.create 1) 0 1 |> ignore;
      (*Inotify.rm_watch watcher.fd watcher.wd*)
    end
  end

