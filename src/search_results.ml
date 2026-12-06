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

open GUtil
open Utils
module ColorOps = Color
open Merlin_j

module Log = Common.Log.Make(struct let prefix = __MODULE__ end)
let _ =
  Log.set_print_timestamp true;
  Log.set_verbosity `DEBUG

type t = {
  filename          : string;
  real_filename     : string;
  timestamp         : float;
  mutable locations : locations;
}

and locations =
  | Offset of (string option * Merlin_j.range) list
  | Mark of (string option * GText.buffer * Gtk.text_mark * Gtk.text_mark) list

let count_locations {locations; _} =
  match locations with
  | Offset locs -> List.length locs
  | Mark locs -> List.length locs

let ranges_of_locations = function
  | Offset locs -> List.map (fun (_, range) -> range.start.col, range.stop.col) locs
  | Mark marks -> List.map begin fun (_, buffer, m1, m2) ->
      let start = (buffer#get_iter (`MARK m1))#line_index in
      let stop = (buffer#get_iter (`MARK m2))#line_index in
      start, stop
    end marks

(** widget *)
class widget ~editor(* : Editor.editor)*) ?packing () =
  let search_started    = new search_started () in
  let search_finished   = new search_finished () in
  let vbox              = GPack.vbox ?packing () in
  let paned             = GPack.paned `HORIZONTAL ~packing:vbox#add () in
  (* Toolbar *)
  let toolbar           = GButton.toolbar ~orientation:`HORIZONTAL ~packing:vbox#pack () in
  let button_stop       = GButton.tool_button ~packing:toolbar#insert () in
  let _                 = button_stop#set_label_widget (Gtk_util.label_icon ~color:"red" Icon_set.search_stop)#coerce in
  let _                 = GButton.separator_tool_item ~packing:toolbar#insert () in
  let button_prev_file  = GButton.tool_button ~packing:toolbar#insert () in
  let _                 = button_prev_file#misc#set_tooltip_text "Previous file" in
  let _                 = button_prev_file#set_label_widget (Gtk_util.label_icon Icon_set.search_prev_page)#coerce in
  let button_prev_line  = GButton.tool_button ~packing:toolbar#insert () in
  let _                 = button_prev_line#misc#set_tooltip_text "Previous line" in
  let _                 = button_prev_line#set_label_widget (Gtk_util.label_icon Icon_set.search_prev_line)#coerce in
  let button_next_line  = GButton.tool_button ~packing:toolbar#insert () in
  let _                 = button_next_line#misc#set_tooltip_text "Next line" in
  let _                 = button_next_line#set_label_widget (Gtk_util.label_icon Icon_set.search_next_line)#coerce in
  let button_next_file  = GButton.tool_button ~packing:toolbar#insert () in
  let _                 = button_next_file#misc#set_tooltip_text "Next file" in
  let _                 = button_next_file#set_label_widget (Gtk_util.label_icon Icon_set.search_next_page)#coerce in
  let _                 = GButton.separator_tool_item ~packing:toolbar#insert () in
  let button_remove     = GButton.tool_button ~packing:toolbar#insert () in
  let _                 = button_remove#misc#set_tooltip_text "Remove entry" in
  let _                 = button_remove#set_label_widget (Gtk_util.label_icon Icon_set.search_remove)#coerce in
  let _                 = GButton.separator_tool_item ~packing:toolbar#insert () in
  let button_restart    = GButton.tool_button ~packing:toolbar#insert () in
  let _                 = button_restart#misc#set_tooltip_text "Repeat current search" in
  let _                 = button_restart#set_label_widget (Gtk_util.label_icon Icon_set.search_repeat)#coerce in
  let button_new_search = GButton.tool_button ~packing:toolbar#insert () in
  let _                 = button_new_search#misc#set_tooltip_text "New search" in
  let _                 = button_new_search#set_label_widget (Gtk_util.label_icon Icon_set.search_new)#coerce in
  let _                 = GButton.separator_tool_item ~packing:toolbar#insert () in
  let button_detach     = GButton.tool_button ~label:"Detach" ~packing:toolbar#insert () in
  let _                 = button_detach#set_label_widget (Gtk_util.label_icon Icon_set.detach_window)#coerce in
  let _                 = GButton.separator_tool_item ~packing:toolbar#insert () in
  let item_message      = GButton.tool_item ~packing:toolbar#insert () in
  let label_message     = GMisc.label ~markup:"" ~packing:item_message#add () in
  (* Scrolled windows *)
  let lsw               = GBin.scrolled_window ~shadow_type:`IN ~hpolicy:`NEVER ~vpolicy:`AUTOMATIC
      ~packing:(paned#pack1 ~resize:false ~shrink:true) () in
  let rsw               = GBin.scrolled_window ~shadow_type:`IN ~hpolicy:`AUTOMATIC ~vpolicy:`AUTOMATIC
      ~packing:(paned#pack2 ~resize:true ~shrink:true) () in
  (* Model and view for files *)
  let cols              = new GTree.column_list in
  let col_file          = cols#add Gobject.Data.string in
  let col_hits          = cols#add Gobject.Data.int in
  let col_path          = cols#add Gobject.Data.string in
  let col_entry         = cols#add Gobject.Data.caml in
  let col_nlines        = cols#add Gobject.Data.int in
  let model_files       = GTree.list_store cols in
  let view_files        = GTree.view ~model:model_files ~headers_clickable:true ~packing:lsw#add () in
  let _                 = view_files#misc#set_property "enable-grid-lines" (`INT 3) in
  let renderer          = GTree.cell_renderer_text [(*`STRETCH `CONDENSED*) `YPAD 0] in
  let vc_file           = GTree.view_column ~title:"File" ~renderer:(renderer, ["text", col_file]) () in
  let vc_hits           = GTree.view_column ~title:"Hits" ~renderer:(renderer, ["text", col_hits]) () in
  let vc_path           = GTree.view_column ~title:"Directory" ~renderer:(renderer, ["text", col_path]) () in
  let _                 = view_files#append_column vc_file in
  let _                 = view_files#append_column vc_hits in
  let _                 = view_files#append_column vc_path in
  let _                 = vc_file#set_resizable true in
  let _                 = vc_hits#set_resizable true in
  let _                 = vc_path#set_resizable true in
  let _                 = vc_file#set_sort_column_id 0 in
  let _                 = vc_hits#set_sort_column_id 1 in
  let _                 = vc_path#set_sort_column_id 2 in
  (* Model and view for lines *)
  let open Preferences in
  let pref              = preferences#get in
  let editor_bg_color_user = ?? (pref.Settings_j.editor_bg_color_user) in
  let cols              = new GTree.column_list in
  let col_icon          = cols#add Gobject.Data.string_option in
  let col_markup        = cols#add Gobject.Data.string in
  let col_line_num      = cols#add Gobject.Data.int in
  let col_matches_num   = cols#add Gobject.Data.string_option in
  let col_locations     = cols#add Gobject.Data.caml in
  let model_lines       = GTree.list_store cols in
  let view_lines        = GTree.view ~model:model_lines ~headers_visible:false ~packing:rsw#add () in
  let _                 = view_lines#misc#set_property "enable-grid-lines" (`INT 2) in
  let renderer          = GTree.cell_renderer_text [`YPAD 0; `XPAD 0; `XALIGN 1.0; `CELL_BACKGROUND editor_bg_color_user] in
  let renderer_matches_num = GTree.cell_renderer_text [`YPAD 0; `XPAD 0; `XALIGN 0.5; `SCALE `SMALL; `CELL_BACKGROUND editor_bg_color_user] in
  let renderer_markup   = GTree.cell_renderer_text [`YPAD 2; `XPAD 0; `CELL_BACKGROUND editor_bg_color_user ] in
  let renderer_pixbuf   = GTree.cell_renderer_text [`FAMILY "OCamlEditor"; `YPAD 0; `XPAD 0; `CELL_BACKGROUND editor_bg_color_user] in
  let vc_line_num       = GTree.view_column ~title:"" () in
  let _                 = vc_line_num#pack ~expand:false renderer_pixbuf in
  let _                 = vc_line_num#pack ~expand:false renderer_matches_num in
  let _                 = vc_line_num#pack ~expand:true renderer in
  let _                 = vc_line_num#add_attribute renderer_pixbuf "text" col_icon in
  let _                 = vc_line_num#add_attribute renderer_matches_num "markup" col_matches_num in
  let _                 = vc_line_num#add_attribute renderer "markup" col_line_num in
  let vc_markup         = GTree.view_column ~title:"" ~renderer:(renderer_markup, ["markup", col_markup]) () in
  let _                 = view_lines#append_column vc_line_num in
  let _                 = view_lines#append_column vc_markup in
  (*  *)
  let _                 = view_lines#misc#modify_bg [
      `NORMAL,   `NAME editor_bg_color_user;
      `SELECTED, `COLOR (Preferences.editor_tag_bg_color "current_line_highlight");
      `ACTIVE,   `COLOR (Preferences.editor_tag_bg_color "current_line_highlight");
    ] in
  let _                 = view_lines#misc#modify_text [
      `SELECTED, `COLOR (Preferences.editor_tag_color "lident");
      `NORMAL,   `COLOR (Preferences.editor_tag_color "lident");
      `ACTIVE,   `COLOR (Preferences.editor_tag_color "lident");
    ] in
  let _ = view_lines#misc#modify_font_by_name pref.Settings_j.editor_base_font in
  object (self)
    inherit GObj.widget vbox#as_widget
    inherit Messages.page ~role:"search-results"

    val project = editor#project
    val mutable canceled = false
    val mutable hits = 0
    val mutable count_dirs = 0
    val mutable count_files = 0
    val mutable results = []
    val mutable signal_lines_selection_changed = None

    initializer
      toolbar#misc#style_context#add_class "search-results-toolbar";
      ignore (button_detach#connect#clicked ~callback:(fun () -> self#detach button_detach));
      ignore (button_remove#connect#clicked ~callback:self#remove_entry);
      ignore (button_stop#connect#clicked ~callback:(fun () -> canceled <- true));
      ignore (button_restart#connect#clicked ~callback:self#start_search);
      ignore (button_new_search#connect#clicked ~callback:self#new_search);
      ignore (button_prev_file#connect#clicked ~callback:self#prev_file);
      ignore (button_next_file#connect#clicked ~callback:self#next_file);
      ignore (button_prev_line#connect#clicked ~callback:self#prev_line);
      ignore (button_next_line#connect#clicked ~callback:self#next_line);
      button_stop#misc#set_sensitive false;
      (* Search signals *)
      ignore (self#connect#search_started ~callback:(fun () -> button_stop#misc#set_sensitive true));
      ignore (self#connect#after#search_finished ~callback:(fun () -> button_stop#misc#set_sensitive false));
      (* Selection changed signals *)
      ignore (view_files#selection#connect#changed ~callback:self#files_selection_changed);
      signal_lines_selection_changed <- Some (view_lines#selection#connect#changed ~callback:self#lines_selection_changed);
      (* Row activated signals *)
      ignore (view_files#connect#row_activated ~callback:self#row_file_activated);
      ignore (view_lines#connect#row_activated ~callback:self#row_line_activated);
      (* Search finished *)
      ignore (self#connect#search_finished ~callback:begin fun () ->
          self#is_working#set false;
          self#present ();
        end);
      ignore (vbox#connect#destroy ~callback:self#destroy_marks);
      (* Tooltips *)
      let set_tooltips view f =
        view#misc#set_has_tooltip true;
        ignore (view#misc#connect#query_tooltip ~callback: begin fun ~x ~y ~kbd tooltip ->
            try
              begin
                match GtkTree.TreeView.Tooltip.get_context view#as_tree_view ~x ~y ~kbd with
                | (x, y, Some (_, _, row)) ->
                    begin
                      match view#get_path_at_pos ~x ~y with
                      | Some (tpath, _, _, _) ->
                          f tooltip row;
                          GtkTree.TreeView.Tooltip.set_row view#as_tree_view tooltip tpath;
                          true
                      | _ -> false
                    end
                | _ -> false
              end
            with Not_found | Gpointer.Null -> false
          end);
      in
      set_tooltips view_files begin fun tooltip row ->
        let filename = (model_files#get ~row ~column:col_path) // (model_files#get ~row ~column:col_file) in
        GtkBase.Tooltip.set_text tooltip filename;
      end;
      (*set_tooltips view_lines begin fun tooltip row ->
        let line = model_lines#get ~row ~column:col_markup in
        GtkBase.Tooltip.set_markup tooltip line;
        end;*)

    method start_search () =
      let old_filename =
        match view_files#selection#get_selected_rows with
        | path :: _ ->
            let row = model_files#get_iter path in
            let entry = model_files#get ~row ~column:col_entry in
            Some entry.filename
        | _ -> None
      in
      search_started#call ();
      search_finished#call ();
      match old_filename with
      | Some old_filename ->
          model_files#foreach begin fun _ row ->
            let entry = model_files#get ~row ~column:col_entry in
            if entry.filename = old_filename then begin
              view_files#selection#select_iter row;
              true
            end else false
          end
      | _ -> view_files#selection#select_path (GTree.Path.create [0]);

    method set_results : t list -> unit = fun res ->
      self#clear();
      let dirs = ref [] in
      results <- res;
      List.iter begin fun ({filename; _} as entry) ->
        let row_hits = count_locations entry in
        let dir = Filename.dirname filename in
        dirs := dir :: !dirs;
        hits <- hits + row_hits;
        count_files <- count_files + 1;
        count_dirs <- count_dirs + (if List.mem dir !dirs then 0 else 1);
        let row = model_files#append () in
        model_files#set ~row ~column:col_file (Filename.basename filename);
        model_files#set ~row ~column:col_path dir;
        model_files#set ~row ~column:col_hits row_hits;
        model_files#set ~row ~column:col_entry entry;
      end results;

    method private files_selection_changed () =
      Gaux.may signal_lines_selection_changed ~f:view_lines#selection#misc#handler_block;
      view_lines#selection#unselect_all ();
      model_lines#clear();
      begin
        match view_files#selection#get_selected_rows with
        | path :: _ ->
            let row = model_files#get_iter path in
            let entry = model_files#get ~row ~column:col_entry in
            let nlines = self#set_locations entry in
            model_files#set ~row ~column:col_nlines nlines
        | _ -> ()
      end;
      Gaux.may signal_lines_selection_changed ~f:view_lines#selection#misc#handler_unblock;

    method private set_locations {real_filename; locations; _} =
      let locations_in_lines =
        let lines =
          match locations with
          | Offset locs ->
              let line_nums = List.map (fun (_, range) -> range.start.line) locs in
              Utils.get_lines_from_file ~filename:real_filename line_nums
          | Mark locs ->
              List.sort (fun (n1, _) (n2, _) -> compare n1 n2)
                (List.fold_left begin fun acc (_, (buffer : GText.buffer), mark_start, _) ->
                    let iter = buffer#get_iter (`MARK mark_start) in
                    let lnum = iter#line + 1 in
                    if List.mem_assoc lnum acc then acc else
                      let start = iter#set_line_index 0 in
                      let stop = iter#forward_to_line_end in (* TODO crashed here (forward_to_line_end) *)
                      let text = buffer#get_text ~start ~stop () in
                      (lnum, text) :: acc
                  end [] locs)
        in
        List.map begin fun (lnum, line) ->
          let line_locs =
            match locations with
            | Offset locs -> Offset (List.filter (fun (_, range) -> lnum = range.start.line) locs)
            | Mark locs -> Mark (List.filter begin fun (_, buffer, mark_start, _) ->
                let iter = buffer#get_iter (`MARK mark_start) in
                lnum = iter#line + 1
              end locs)
          in
          (lnum, line, line_locs)
        end lines
      in
      let parse = Lexical_markup.parse Preferences.preferences#get in
      locations_in_lines |> List.iter begin fun (lnum, line, line_locs) ->
        (*Printf.printf "%d: %s\n%!" lnum line;*)
        let ranges = ranges_of_locations line_locs in
        let markup = parse ~highlights:ranges line in
        let markup = Convert.to_utf8 markup in
        let pixbuf =
          match line_locs with
          | Offset locs -> List.fold_left (fun acc (pixbuf, _) -> max pixbuf acc) None locs
          | Mark locs -> List.fold_left (fun acc (pixbuf, _, _, _) -> max pixbuf acc) None locs
        in
        let row = model_lines#append () in
        model_lines#set ~row ~column:col_locations line_locs;
        model_lines#set ~row ~column:col_icon pixbuf;
        model_lines#set ~row ~column:col_line_num lnum;
        model_lines#set ~row ~column:col_markup markup;
        let len = match line_locs with Offset x -> List.length x | Mark x -> List.length x in
        if len > 1 then model_lines#set ~row ~column:col_matches_num
            (Some (String.concat "" ["<i>"; (string_of_int len); "</i>"]))
      end;
      List.length locations_in_lines

    method private lines_selection_changed ?(focus=false) () =
      match view_files#selection#get_selected_rows with
      | path :: _ ->
          let row = model_files#get_iter path in
          let {filename; _} as entry = model_files#get ~row ~column:col_entry in
          begin
            match editor#get_page (`FILENAME filename) with
            | Some page ->
                if not page#load_complete then (editor#load_page ?scroll:(Some false) page);
                begin
                  match view_lines#selection#get_selected_rows with
                  | path :: _ ->
                      let buffer = page#buffer in
                      let row = model_lines#get_iter path in
                      let line_locs = model_lines#get ~row ~column:col_locations in
                      begin
                        match line_locs with
                        | Offset _ ->
                            entry.locations <- self#create_marks ~buffer:buffer#as_gtext_buffer ~locations:entry.locations;
                            signal_lines_selection_changed |> Option.iter view_lines#selection#misc#handler_block;
                            model_lines#clear();
                            ignore (self#set_locations entry);
                            signal_lines_selection_changed |> Option.iter view_lines#selection#misc#handler_unblock;
                            view_lines#selection#select_path path;
                        | Mark ((_, buffer, mark_start, mark_stop) :: _) ->
                            let old = page#view#options#mark_occurrences in
                            page#view#options#set_mark_occurrences (false, false, "");
                            let is_deleted = GtkText.Mark.get_deleted mark_start in
                            if not is_deleted then begin
                              let start = buffer#get_iter (`MARK mark_start) in
                              let stop = buffer#get_iter (`MARK mark_stop) in
                              buffer#select_range start stop;
                              page#ocaml_view#scroll_aligned start;
                              editor#goto_view page#view;
                              page#view#options#set_mark_occurrences old;
                              if focus then page#view#misc#grab_focus()
                            end else
                              Printf.eprintf "%s\n%!" (Printexc.raw_backtrace_to_string (Printexc.get_callstack 15));
                        | Mark _ -> assert false
                      end
                  | _ -> ()
                end
            | _ ->
                ignore (editor#open_file ~active:false ~offset:0 ?remote:None filename);
                self#lines_selection_changed()
          end;
      | _ -> ()

    method private create_marks ~(buffer : GText.buffer) ~locations =
      match locations with
      | (Mark _) as x -> x
      | Offset locs ->
          Mark begin
            List.map begin fun (pixbuf, range) ->
              if range.start.col >= 0 && range.stop.col >= 0 then begin
                let start = buffer#get_iter (`LINECHAR (range.start.line - 1, range.start.col)) in
                let start = buffer#get_iter (`OFFSET start#offset) in
                (* TODO Crashed here
                   (gdb) bt
                   #0  0x00007f36a919e7b7 in g_log_structured_array () at /lib/x86_64-linux-gnu/libglib-2.0.so.0
                   #1  0x00007f36a919ebde in g_log_default_handler () at /lib/x86_64-linux-gnu/libglib-2.0.so.0
                   #2  0x00007f36a919ee47 in g_logv () at /lib/x86_64-linux-gnu/libglib-2.0.so.0
                   #3  0x00007f36a919f0df in g_log () at /lib/x86_64-linux-gnu/libglib-2.0.so.0
                   #4  0x00007f36a95db1be in  () at /lib/x86_64-linux-gnu/libgtk-x11-2.0.so.0
                   #5  0x00007f36a95e07c2 in  () at /lib/x86_64-linux-gnu/libgtk-x11-2.0.so.0
                   #6  0x0000563cb56525aa in ml_gtk_text_buffer_get_iter_at_line_offset ()
                   #7  0x0000563cb5699e2b in <signal handler called> ()
                   #8  0x0000563cb555af89 in camlGText.fun_5389 ()
                   #9  0x0000563cb5099a19 in camlSearch_results.fun_3850 () at search_results.ml:389
                   #10 0x0000563cb55d4a5d in camlStdlib__List.map_333 () at list.ml:86
                   #11 0x0000563cb5091c30 in camlSearch_results.fun_3848 () at search_results.ml:384
                   #12 0x0000563cb5092364 in camlSearch_results.fun_inner_3840 () at search_results.ml:356
                   #13 0x0000563cb54dad33 in camlGtkSignal.safe_call_inner_803 ()
                   #14 0x0000563cb54dbee8 in camlGtkSignal.callback_657 ()
                   #15 0x0000563cb5699f00 in <signal handler called> ()
                   #16 0x0000563cb5673a30 in caml_callback_exn (closure=<optimized out>, arg=<optimized out>) at runtime/callback.c:208
                   #17 0x0000563cb56469d4 in marshal_core ()
                   #18 0x0000563cb5646a7c in marshal ()
                   #19 0x00007f36a92923b0 in g_closure_invoke () at /lib/x86_64-linux-gnu/libgobject-2.0.so.0
                   #20 0x00007f36a92a5076 in  () at /lib/x86_64-linux-gnu/libgobject-2.0.so.0
                   #21 0x00007f36a92abbf5 in g_signal_emit_valist () at /lib/x86_64-linux-gnu/libgobject-2.0.so.0
                   #22 0x00007f36a92abdbf in g_signal_emit () at /lib/x86_64-linux-gnu/libgobject-2.0.so.0
                   #23 0x00007f36a9636eab in  () at /lib/x86_64-linux-gnu/libgtk-x11-2.0.so.0
                   #24 0x00007f36a963b03d in  () at /lib/x86_64-linux-gnu/libgtk-x11-2.0.so.0
                   #25 0x00007f36a95374c7 in  () at /lib/x86_64-linux-gnu/libgtk-x11-2.0.so.0
                   #26 0x00007f36a92923b0 in g_closure_invoke () at /lib/x86_64-linux-gnu/libgobject-2.0.so.0
                   #27 0x00007f36a92a51a5 in  () at /lib/x86_64-linux-gnu/libgobject-2.0.so.0
                   #28 0x00007f36a92ab42d in g_signal_emit_valist () at /lib/x86_64-linux-gnu/libgobject-2.0.so.0
                   #29 0x00007f36a92abdbf in g_signal_emit () at /lib/x86_64-linux-gnu/libgobject-2.0.so.0
                   #30 0x00007f36a9655434 in  () at /lib/x86_64-linux-gnu/libgtk-x11-2.0.so.0
                   #31 0x00007f36a9535b14 in gtk_propagate_event () at /lib/x86_64-linux-gnu/libgtk-x11-2.0.so.0
                   #32 0x00007f36a9535f7b in gtk_main_do_event () at /lib/x86_64-linux-gnu/libgtk-x11-2.0.so.0
                   #33 0x00007f36a93a42ac in  () at /lib/x86_64-linux-gnu/libgdk-x11-2.0.so.0
                   #34 0x00007f36a9197789 in g_main_context_dispatch () at /lib/x86_64-linux-gnu/libglib-2.0.so.0
                   #35 0x00007f36a9197a18 in  () at /lib/x86_64-linux-gnu/libglib-2.0.so.0
                   #36 0x00007f36a9197aac in g_main_context_iteration () at /lib/x86_64-linux-gnu/libglib-2.0.so.0
                   #37 0x0000563cb56459f8 in ml_g_main_iteration ()
                   #38 0x0000563cb5699e2b in <signal handler called> ()
                   #39 0x0000563cb54c10b7 in camlGtkThread.thread_main_real_569 ()
                   #40 0x0000563cb5612dc5 in camlStdlib__Printexc.print_454 () at printexc.ml:88
                   #41 0x0000563cb4f0c899 in camlOcamleditor.entry () at ocamleditor.ml:151
                   #42 0x0000563cb4f00af7 in caml_program ()
                   #43 0x0000563cb5699f00 in <signal handler called> ()
                   #44 0x0000563cb56998ad in caml_startup_common (pooling=<optimized out>, argv=0x7ffe6f43f5a8) at runtime/startup_nat.c:127
                   #45 caml_startup_common (argv=0x7ffe6f43f5a8, pooling=<optimized out>) at runtime/startup_nat.c:86
                   #46 0x0000563cb569991b in caml_startup_exn (argv=<optimized out>) at runtime/startup_nat.c:134
                   #47 caml_startup (argv=<optimized out>) at runtime/startup_nat.c:139
                   #48 caml_main (argv=<optimized out>) at runtime/startup_nat.c:146
                *)
                let stop = buffer#get_iter (`LINECHAR (range.stop.line - 1, range.stop.col)) in
                let stop = buffer#get_iter (`OFFSET stop#offset) in
                let mark_start = buffer#create_mark start in
                let mark_stop = buffer#create_mark stop in
                pixbuf, buffer, mark_start, mark_stop
              end else begin
                let start = buffer#get_iter `INSERT in
                let mark_start = buffer#create_mark start in
                let mark_stop = buffer#create_mark start in
                pixbuf, buffer, mark_start, mark_stop
              end;
            end locs
          end

    method private destroy_marks () =
      List.iter begin fun res ->
        match res.locations with
        | Offset _ -> ()
        | Mark marks ->
            List.iter begin fun (_, buffer, m1, m2) ->
              (try buffer#delete_mark (`MARK m1) with GText.No_such_mark _ -> ());
              (try buffer#delete_mark (`MARK m2) with GText.No_such_mark _ -> ());
            end marks;
      end results

    method private row_line_activated _ _ = self#lines_selection_changed ~focus:true ()

    method private row_file_activated path _ =
      let row = model_files#get_iter path in
      let entry = model_files#get ~row ~column:col_entry in
      if count_locations entry = 1 then begin
        let path0 = GTree.Path.create [0] in
        view_lines#selection#select_path path0;
        self#row_line_activated path0 vc_line_num
      end

    method clear () =
      hits <- 0;
      count_dirs <- 0;
      count_files <- 0;
      results <- [];
      canceled <- false;
      GtkThread.sync view_lines#misc#set_sensitive true;
      GtkThread.sync model_lines#clear ();
      GtkThread.sync model_files#clear ();
      GtkThread.sync self#destroy_marks ();
      GtkThread.sync label_message#set_label "Searching...";

    method prev_file () =
      let path = match view_files#selection#get_selected_rows with
        | path :: _ ->
            ignore (GTree.Path.prev path);
            path
        | _ -> GTree.Path.create [List.length results - 1]
      in
      view_files#selection#select_path path;
      view_files#scroll_to_cell ~align:(0.6, 0.0) path vc_file;

    method next_file () =
      let path = match view_files#selection#get_selected_rows with
        | path :: _ ->
            GTree.Path.next path;
            path
        | _ -> GTree.Path.create [0]
      in
      view_files#selection#select_path path;
      if (GTree.Path.get_indices path).(0) < List.length results then
        view_files#scroll_to_cell ~align:(0.4, 0.0) path vc_file;

    method prev_line () = self#move_line `PREV
    method next_line () = self#move_line `NEXT

    method private move_line dir =
      let get_last () =
        match view_files#selection#get_selected_rows with
        | path :: _ ->
            let nlines = model_files#get ~row:(model_files#get_iter path) ~column:col_nlines in
            Some (GTree.Path.create [nlines -1])
        | _ -> None
      in
      let path =
        match view_lines#selection#get_selected_rows with
        | [] when dir = `NEXT -> Some (GTree.Path.create [0])
        | [] when dir = `PREV -> get_last()
        | path :: _ when dir = `NEXT ->
            begin
              match get_last() with
              | Some last when GTree.Path.to_string last = GTree.Path.to_string path -> Some (GTree.Path.create [0])
              | _ -> GTree.Path.next path; Some path
            end;
        | path :: _ when dir = `PREV ->
            if GTree.Path.prev path then (Some path) else (get_last())
        | _ -> None
      in
      Gaux.may path ~f:begin fun path ->
        view_lines#selection#select_path path;
        view_lines#scroll_to_cell path vc_line_num;
      end

    method remove_entry () =
      match view_files#selection#get_selected_rows with
      | path :: _ ->
          let next =
            if GTree.Path.to_string path = GTree.Path.to_string (GTree.Path.create [count_files - 1])
            then let next = GTree.Path.copy path in ignore ((GTree.Path.prev next)); next
            else path
          in
          ignore (model_files#remove (model_files#get_iter path));
          count_files <- count_files - 1;
          view_files#selection#select_path next;
          view_files#scroll_to_cell ~align:(0.5, 0.0) next vc_file;
      | _ -> ()

    (*method parent_changed messages = ()*)
    method new_search () = ()
    method button_stop = button_stop
    method button_remove = button_remove
    method button_restart = button_restart
    method button_new_search = button_new_search
    method button_prev_file = button_prev_file
    method button_next_file = button_next_file
    method button_prev_line = button_prev_line
    method button_next_line = button_next_line
    method label_message = label_message

    method connect = new signals ~search_started ~search_finished
  end

and search_started () = object inherit [unit] signal () end
and search_finished () = object inherit [unit] signal () end
and signals ~search_started ~search_finished =
  object
    inherit ml_signals [search_started#disconnect; search_finished#disconnect]
    method search_started = search_started#connect ~after
    method search_finished = search_finished#connect ~after
  end
