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

(** Undo manager for [GText.buffer]: a thin adapter over {!Undo_history}. *)

open GUtil
module H = Undo_history

class manager ~(buffer : GText.buffer) =
  let iter offset = buffer#get_iter (`OFFSET offset) in
  let selection () =
    (buffer#get_iter `INSERT)#offset, (buffer#get_iter `SEL_BOUND)#offset in
  let select (ins, bound) = buffer#select_range (iter ins) (iter bound) in
  (* True while we change the buffer ourselves: nothing must be recorded. *)
  let replaying = ref false in
  let silently f =
    let was = !replaying in
    replaying := true;
    Fun.protect ~finally:(fun () -> replaying := was) f in
  let rec apply = function
    | H.Insert { pos; text } -> buffer#insert ~iter:(iter pos) text
    | H.Delete { pos; text } ->
        buffer#delete ~start:(iter pos) ~stop:(iter (pos + Glib.Utf8.length text))
    | H.Custom c -> ignore (c.run ())
    | H.Group changes -> List.iter apply changes in
  object (self)
    val undo = new signal ()
    val redo = new signal ()
    val can_undo_changed = new signal ()
    val can_redo_changed = new signal ()
    val mutable history = H.empty
    val mutable enabled = false (* undo is initially disabled *)

    initializer
      (* Both handlers run before the buffer is actually modified. *)
      ignore (buffer#connect#insert_text ~callback:begin fun start text ->
          if self#recording && text <> "" then begin
            let pos = start#offset and length = Glib.Utf8.length text in
            let stop = pos + length in
            let kind = if length = 1 && text <> "\n" then H.Typing else H.Atomic in
            self#record kind
              { H.name = ""; change = H.Insert { pos; text };
                before = selection (); after = stop, stop }
          end
        end);
      ignore (buffer#connect#delete_range ~callback:begin fun ~start ~stop ->
          if self#recording then begin
            let pos = start#offset in
            let text = buffer#get_text ~start ~stop () in
            let sel_start, sel_stop = buffer#selection_bounds in
            let is_selection = sel_start#equal start && sel_stop#equal stop in
            self#record (if is_selection then H.Atomic else H.Typing)
              { H.name = ""; change = H.Delete { pos; text };
                before = selection (); after = pos, pos }
          end
        end)

    method private recording = enabled && not !replaying

    method private set_history h =
      history <- h;
      can_undo_changed#call self#can_undo;
      can_redo_changed#call self#can_redo

    method private record kind entry =
      self#set_history (H.record ~len:Glib.Utf8.length kind entry history)

    method begin_block ~name =
      buffer#begin_user_action ();
      history <- H.begin_block name (selection ()) history

    method end_block () =
      if history.H.frames <> [] then begin
        self#set_history (H.end_block (selection ()) history);
        buffer#end_user_action ()
      end

    method private close_blocks () =
      while history.H.frames <> [] do self#end_block () done

    method func f ~inverse =
      buffer#begin_user_action ();
      Fun.protect ~finally:buffer#end_user_action begin fun () ->
        if not self#recording then ignore (f ())
        else begin
          let before = selection () in
          if silently f then
            self#record H.Atomic
              { H.name = ""; change = H.Custom { run = f; revert = inverse };
                before; after = selection () }
        end
      end

    (* If the cursor is not where the change happened, the first call only
       moves it there and returns [false]. *)
    method private travel move orient notify =
      enabled && begin
        self#close_blocks ();
        match move history with
        | None -> false
        | Some (entry, next) ->
            let change, expected, target = orient entry in
            if selection () <> expected then (select expected; false)
            else begin
              silently (fun () -> apply change);
              select target;
              self#set_history next;
              notify#call entry.H.name;
              true
            end
      end

    method undo () =
      self#travel H.undo (fun e -> H.invert e.H.change, e.H.after, e.H.before) undo

    method redo () =
      self#travel H.redo (fun e -> e.H.change, e.H.before, e.H.after) redo

    method enable () = enabled <- true

    method disable () =
      history <- H.seal history;
      enabled <- false

    method is_enabled = enabled
    method can_undo = H.can_undo history
    method can_redo = H.can_redo history

    (** Maximum number of undo steps; applied from the next change on. *)
    method set_limit n = history <- { history with H.limit = max 1 n }

    method length = List.length history.H.past, List.length history.H.future

    method stats =
      let bytes x = Obj.reachable_words (Obj.repr x) * (Sys.word_size / 8) in
      List.length history.H.past, bytes history.H.past,
      List.length history.H.future, bytes history.H.future

    method connect = new manager_signals ~undo ~redo ~can_undo_changed ~can_redo_changed
  end

and manager_signals ~undo ~redo ~can_undo_changed ~can_redo_changed =
  object
    inherit ml_signals [ undo#disconnect; redo#disconnect; can_undo_changed#disconnect; can_redo_changed#disconnect ]
    method can_undo_changed ~callback = can_undo_changed#connect ~after ~callback
    method can_redo_changed ~callback = can_redo_changed#connect ~after ~callback
    method undo ~callback = undo#connect ~after ~callback:(fun name -> callback ~name)
    method redo ~callback = redo#connect ~after ~callback:(fun name -> callback ~name)
  end
