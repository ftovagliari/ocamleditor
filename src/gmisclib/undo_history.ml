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

(** Pure undo/redo history: no GTK here. *)

type span = { pos : int; text : string } (* [pos] is a character offset *)

type selection = int * int (* insert mark, selection bound *)

type change =
  | Insert of span
  | Delete of span
  | Custom of { run : unit -> bool; revert : unit -> bool }
  | Group of change list (* in execution order *)

type entry = {
  name : string;       (* block name, or "" *)
  change : change;
  before : selection;
  after : selection;
}

type kind =
  | Typing (* may be coalesced with the previous entry *)
  | Atomic (* always an undo step of its own *)

type frame = {
  label : string;
  start : selection;
  changes : change list; (* most recent first *)
}

type t = {
  past : entry list;
  future : entry list;
  frames : frame list; (* open blocks, innermost first *)
  sealed : bool;       (* the head of [past] cannot be extended *)
  limit : int;         (* maximum length of [past] *)
}

let empty = { past = []; future = []; frames = []; sealed = true; limit = max_int }

let rec invert = function
  | Insert s -> Delete s
  | Delete s -> Insert s
  | Custom c -> Custom { run = c.revert; revert = c.run }
  | Group cs -> Group (List.rev_map invert cs)

(** The single change equivalent to [prev] followed by [next], if any.
    [len] is the length of a string in characters. *)
let merge ~len prev next =
  match prev, next with
  | Insert a, Insert b when b.pos = a.pos + len a.text ->
      Some (Insert { a with text = a.text ^ b.text })
  | Delete a, Delete b when b.pos = a.pos -> (* Del key *)
      Some (Delete { a with text = a.text ^ b.text })
  | Delete a, Delete b when b.pos + len b.text = a.pos -> (* Backspace *)
      Some (Delete { pos = b.pos; text = b.text ^ a.text })
  | _ -> None

let push entry h =
  { h with past = List.filteri (fun i _ -> i < h.limit) (entry :: h.past); future = [] }

let add_to_frame change frame = { frame with changes = change :: frame.changes }

let record ~len kind entry h =
  match h.frames with
  | frame :: frames ->
      { h with frames = add_to_frame entry.change frame :: frames; future = []; sealed = true }
  | [] ->
      let merged =
        match kind, h.sealed, h.past with
        | Typing, false, prev :: past ->
            merge ~len prev.change entry.change
            |> Option.map (fun change -> { prev with change; after = entry.after } :: past)
        | _ -> None
      in
      let sealed = kind = Atomic in
      match merged with
      | Some past -> { h with past; future = []; sealed }
      | None -> { (push entry h) with sealed }

let seal h = { h with sealed = true }

let begin_block label start h =
  { h with frames = { label; start; changes = [] } :: h.frames; sealed = true }

(* Empty blocks leave no trace. A nested block becomes part of its parent. *)
let end_block after h =
  match h.frames with
  | [] -> h
  | frame :: frames ->
      let h = { h with frames; sealed = true } in
      match frame.changes, frames with
      | [], _ -> h
      | changes, parent :: outer ->
          { h with frames = add_to_frame (Group (List.rev changes)) parent :: outer }
      | changes, [] ->
          let change = Group (List.rev changes) in
          push { name = frame.label; change; before = frame.start; after } h

let undo h =
  match h.past with
  | [] -> None
  | e :: past -> Some (e, { h with past; future = e :: h.future; sealed = true })

let redo h =
  match h.future with
  | [] -> None
  | e :: future -> Some (e, { h with past = e :: h.past; future; sealed = true })

let can_undo h = h.past <> [] || List.exists (fun f -> f.changes <> []) h.frames

let can_redo h = h.future <> []
