open Margin
open Merlin_j
open GUtil
module ColorOps = Color
open Preferences
open Printf
open Cairo_drawable

let is_debug = false
let suppress_invisible = is_debug && false
let enable_transition = ref true

module Log = Common.Log.Make(struct let prefix = "FOLD" end)
let _ =
  Log.set_print_timestamp true;
  Log.set_verbosity (if is_debug then `DEBUG else `ERROR)

exception Invalid_linechar of int * int * int * int

let counter = ref 1

let mk_polygon n r =
  let pi = 3.14189 in
  let m = float n in
  Array.make n r
  |> Array.mapi begin fun i r ->
    let i = float i in
    r *. cos (2. *. pi *. i /. m) |> int_of_float,
    r *. sin (2. *. pi *. i /. m) |> int_of_float
  end

let dot = mk_polygon 4 2.3 |> Array.to_list
let font_desc = ref (Pango.Font.from_string "OCamlEditor 10")

(** Module for working with text regions defined by [GText.iter] pairs.

    A region represents a contiguous span of text bounded by two [GText.iter]
    positions. This module provides operations for containment checking,
    overlap detection, and region arithmetic (subtraction). *)
module Region = struct

  type t = GText.iter * GText.iter

  let to_string ((a, b) : t) = sprintf "(%d, %d)" a#offset b#offset

  (** [region |< container] checks if [region] is completely contained within [container]. *)
  let (|<) ((a, b) : t) ((start, stop) : t) = start#compare a <= 0 && b#compare stop <= 0

  (** [container <|| region] checks if [region] starts before
      [container] but overlaps with it (i.e., extends into [container]). *)
  let (<||) ((a, b) : t) ((start, stop) : t) = a#compare start < 0 && start#compare b <= 0 && b#compare stop <= 0

  (** [container ||> region] checks if [region] starts within [container] but extends beyond it. *)
  let (||>) ((start, stop) : t) ((a, b) : t) = start#compare a <= 0 && a#compare stop < 0 && stop#compare b < 0

  let (!=) ((a, b) : t) ((c, d) : t) = not (a#equal c && b#equal d)

  (** [(--) minuend subtrahend] computes the difference between two regions,
        returning the parts of [minuend] not covered by [subtrahend].  *)
  let (--) (minuend : t) (subtrahend : t) =
    let mstart, mstop = minuend in
    let sstart, sstop = subtrahend in
    (if subtrahend |< minuend then [ mstart, sstart; sstop, mstop ]
     else if minuend |< subtrahend then []
     else if subtrahend <|| minuend then [ sstop, mstop ]
     else if minuend ||> subtrahend then [ mstart, sstart ]
     else [ minuend ])
    |> List.filter (fun (s, e) -> s#compare e < 0)

  (** [filter_maximal_regions regions] filters a list of regions to keep only the
      maximal ones - those that are not contained within any other region in the list.

      A region is considered maximal if no other region in the list contains it.
      This effectively removes redundant regions that are fully covered by larger ones. *)
  let filter_maximal_regions (regions: t list) : t list =
    List.filter begin fun reg ->
      not (List.exists (fun other -> reg != other && (reg |< other)) regions)
    end regions

  (** [difference container regions] computes the difference between a
      container region and a list of regions, returning the parts of the container
      that are not covered by any of the regions.

      This function takes a large region [container] and subtracts all the regions
      in the [regions] list from it, effectively finding the "gaps" or uncovered
      areas within the container.

      @note The function handles overlapping regions correctly by applying
          subtractions sequentially. Each subtraction may split existing
          regions into multiple parts. *)
  let difference (region: t) (regions : t list) : t list =
    regions
    |> List.fold_left begin fun remaining_regions region_to_subtract ->
      remaining_regions
      |> List.fold_left (fun acc region -> (region -- region_to_subtract) @ acc) []
    end [region]
end

type toggle_type = Expand | Collapse

class expander ~(view : Ocaml_text.view) ~tag_highlight ~tag_invisible ?packing () =
  let ebox = GBin.event_box ~show:false ?packing () in
  let markup = if is_debug then sprintf "<span size='x-small'>%d</span>%s" !counter Icon_set.expander_open
    else Icon_set.expander_open in
  let label = Gtk_util.label_icon ~font_size:"medium" markup ~packing:ebox#add in
  let buffer = view#buffer in
  let id = !counter in
  let mark_folding_point_name = sprintf "fold-%d" id in
  let mark_foot_name = sprintf "fold-foot-%d" id in
  let mark_folding_point =
    let m = buffer#create_mark ~name:mark_folding_point_name buffer#start_iter in (* mark placed in the initializer *)
    GtkText.Mark.set_visible m is_debug;
    `MARK m
  in
  let mark_foot =
    let m = buffer#create_mark ~name:mark_foot_name buffer#start_iter in (* mark placed in the initializer *)
    GtkText.Mark.set_visible m is_debug;
    `MARK m
  in
  object (self)
    inherit GObj.widget ebox#as_widget

    (** The expander is invalid if the text it contains has changed and, as
        such, has already been destroyed *)
    val mutable is_valid = true
    val mutable is_expanded = true
    val mutable is_definition = false
    val mutable hash = 0

    val begin_expand = new begin_expand()
    val toggled = new toggled()
    val mutable contains_mark_occurrence : (int * int * string) option = None

    initializer
      incr counter;
      view#add_child_in_window ~child:self#coerce ~which_window:`LEFT ~x:0 ~y:0;
      ebox#misc#set_property "visible-window" (`BOOL is_debug);
      ebox#event#connect#button_press ~callback:begin fun ev ->
        Log.println `DEBUG "BUTTON_PRESS %d %b" self#id is_expanded;
        Gmisclib.Idle.add ~prio:300 (fun () ->
            if is_expanded then self#collapse() else self#expand_node());
        true
      end |> ignore;
      (* Preview of the fold region when the mouse is over the expander. *)
      ebox#event#connect#enter_notify ~callback:begin fun ev ->
        Gdk.Window.set_cursor ebox#misc#window (Gdk.Cursor.create `HAND2);
        if is_expanded then buffer#apply_tag tag_highlight ~start:self#head ~stop:self#foot;
        false
      end |> ignore;
      ebox#event#connect#leave_notify ~callback:begin fun ev ->
        Gdk.Window.set_cursor ebox#misc#window (Gdk.Cursor.create `ARROW);
        if is_expanded then
          (* FIX add tag_highlight again to the nested expanders *)
          buffer#remove_tag tag_highlight ~start:self#head ~stop:self#foot;
        false
      end |> ignore;
      self#misc#connect#destroy ~callback:begin fun () ->
        Log.println `DEBUG "DESTROY %d" self#id;
        buffer#delete_mark mark_folding_point;
        buffer#delete_mark mark_foot
      end |> ignore

    method mark_folding_point_name = mark_folding_point_name
    method mark_foot_name = mark_foot_name

    method hash = hash

    method calculate_hash () =
      Hashtbl.hash (buffer#get_text ~start:self#head ~stop:self#body ())

    method set_is_definition x = is_definition <- x
    method is_definition = is_definition

    method place_marks ~folding_point ~(foot : GText.iter) =
      buffer#move_mark mark_folding_point ~where:folding_point;
      let limit = if foot#ends_line then foot else foot#forward_to_line_end in
      let where =
        (* Handles definitions like "type...{...\n} and ..." or ";;" *)
        let foot =
          match foot#forward_search ~limit ";;" with
          | Some (_, it) -> it
          | _ -> foot
        in
        let it = foot#forward_find_char ~limit Text_util.not_blank in
        if it#ends_line then foot#forward_line#set_line_offset 0 else it
      in
      (* let ... in ... *)
      let where =
        let stop = where#forward_chars 2 in
        if where#get_text ~stop = "in" then begin
          let it = stop#forward_find_char ~limit Text_util.not_blank in
          if it#ends_line then it#forward_line#set_line_offset 0 else (where#set_line_offset 0)
        end else where
      in
      buffer#move_mark mark_foot ~where;
      hash <- self#calculate_hash ()

    (** Check if this expander is still valid (text hasn't changed invalidating it). *)
    method is_valid = is_valid

    method invalidate () =
      self#misc#hide();
      self#expand_node ~transition:false ();
      is_valid <- false;
      self#destroy();

      (** Get the unique identifier of this expander. *)
    method id = id

    (** The iter where the {i folding point} starts. It is between head and body. *)
    method folding_point =
      match mark_folding_point with
      | `MARK m when not (GtkText.Mark.get_deleted m) ->
          buffer#get_iter mark_folding_point
      | _ -> failwith "folding_point deleted"

    (** The start of the region to highlight when the mouse pointer is over the expander. *)
    method private head = self#folding_point#set_line_offset 0

    (** The start of the region to be made invisible when the expander is collapsed. *)
    method body = self#folding_point#forward_to_line_end

    (** The end of the foldable region. *)
    method foot = buffer#get_iter mark_foot

    method is_expanded = is_expanded
    method is_collapsed = not is_expanded

    method contains iter = self#head#compare iter <= 0 && iter#compare self#foot < 0

    (** Checks if the given iterator is within the body of this expander. *)
    method body_contains iter = self#body#compare iter <= 0 && iter#compare self#foot < 0

    (** An expander is visible if its start position does not have a tag with
        the invisible property, that is, if it is not contained in the body of
        another collapsed expander. *)
    method is_visible = not self#is_hidden
    method is_hidden = (self#body#set_line_offset 0)#has_tag tag_invisible

    method expand_node ?transition () =
      if self#is_collapsed then begin
        Log.println `DEBUG "EXPAND %d" self#id;
        let nested = ref [] in
        begin_expand#call nested;
        let segments =
          !nested
          |> List.filter_map (fun e -> if e#is_collapsed then Some (e#body#forward_line, e#foot) else None)
          |> Region.filter_maximal_regions
          |> List.map (fun seg ->
              Log.println `DEBUG "    nested_collapsed: %s" (Region.to_string seg);
              seg)
          |> Region.difference (self#body#forward_line, self#foot)
        in
        label#set_label
          (if is_debug then sprintf "<span size='x-small'>%d</span>%s" id Icon_set.expander_open
           else Icon_set.expander_open);
        is_expanded <- true;
        self#show_region ?transition ~segments ~cont:(fun () -> toggled#call Expand) ();
      end

    method collapse () =
      if self#is_expanded then begin
        Log.println `DEBUG "COLLAPSE %d" self#id;
        let iter = buffer#get_iter `INSERT in
        if iter#compare self#body > 0 && iter#compare self#foot <= 0 then
          buffer#place_cursor ~where:self#folding_point;
        buffer#remove_tag tag_highlight ~start:self#head ~stop:self#foot;
        label#set_label
          (if is_debug then sprintf "<span size='x-small'>%d</span>%s" id Icon_set.expander_closed
           else Icon_set.expander_closed);
        is_expanded <- false;
        self#hide_region ~cont:(fun () -> toggled#call Collapse) ();
      end

    method private transition_lines f start stop k =
      let start_line = start#line in
      let current_line = ref stop#line in
      let step () =
        if not is_valid then false
        else if !current_line <= start_line then begin
          k();
          false
        end else begin
          let rem = !current_line - start_line in
          let chunk = max 1 (rem * 2 / 3) in
          let stop_l = !current_line in
          current_line := !current_line - chunk;
          let start_l = !current_line in
          let start =
            let next = buffer#get_iter (`LINE start_l) in
            if next#is_start then buffer#start_iter else next
          in
          let stop = buffer#get_iter (`LINE stop_l) in
          f ~start ~stop;
          true
        end
      in
      Gmisclib.Timeout.add __FUNCTION__ ~ms:25 ~callback:step |> ignore;

    method private hide_region ?(cont=ignore) () =
      let hide = buffer#apply_tag tag_invisible in
      if !enable_transition then
        self#transition_lines hide self#body#forward_line self#foot cont
      else begin
        (*hide ~start:self#body ~stop:self#foot;*)
        hide ~start:self#body#forward_line ~stop:self#foot;
        cont()
      end;
      if Preferences.preferences#get.Settings_j.editor_code_folding_style = `ELLIPSIS then
        buffer#apply_tag tag_highlight ~start:self#head ~stop:self#head#forward_to_line_end;

    method private show_region ?(segments=[self#body#forward_line, self#foot]) ?(transition=true) ?(cont=ignore) () =
      Log.println `DEBUG "    show_region %d -- %s" self#id (Region.to_string (self#body, self#foot));
      let segments = segments |> List.sort (fun (a, _) (b, _) -> compare a#offset b#offset) in
      let show = buffer#remove_tag tag_invisible in
      if !enable_transition && transition then begin
        match segments with
        | [] -> cont()
        | _ ->
            let remaining = ref (List.length segments) in
            let done_one () =
              decr remaining;
              if !remaining = 0 then cont()
            in
            segments
            |> List.iter begin fun (start, stop) ->
              self#transition_lines show start stop done_one
            end
      end else begin
        segments |> List.iter (fun (start, stop) -> show ~start ~stop);
        cont()
      end;
      buffer#remove_tag tag_highlight ~start:self#head ~stop:self#head#forward_to_line_end;

    method update_highlight () =
      if self#is_collapsed && Preferences.preferences#get.Settings_j.editor_code_folding_style = `ELLIPSIS then
        buffer#apply_tag tag_highlight ~start:self#head ~stop:self#head#forward_to_line_end
      else
        buffer#remove_tag tag_highlight ~start:self#head ~stop:self#head#forward_to_line_end

    method show (top : int) (left : int) (height : int) =
      let y_line, line_h = view#get_line_yrange self#head in
      let y = max 0 (y_line + view#pixels_above_lines) in
      if y + line_h < top || y > top + height || self#is_hidden then begin
        self#misc#hide()
      end else begin
        view#move_child ~child:self#coerce ~x:left ~y;
        self#misc#show();
      end

    (** Sets whether this expander contains a marked occurrence.
        Used for highlighting expanders that contain search results. *)
    method set_contains_mark_occurrence value = contains_mark_occurrence <- value

    (** Returns true if the folded region contains a marked occurrence. *)
    method contains_mark_occurrence = contains_mark_occurrence

    method connect = new signals ~begin_expand ~toggled
  end

and toggled () = object inherit [toggle_type] signal () end
and begin_expand () = object inherit [expander list ref] signal () end
and signals ~begin_expand ~toggled =
  object
    inherit ml_signals [begin_expand#disconnect; toggled#disconnect]
    method begin_expand = begin_expand#connect ~after
    method toggled = toggled#connect ~after
  end

(** A class representing the folding margin for an editor view. This margin manages all the
    expander widgets and synchronizes them with the code structure using Merlin. *)
class margin_fold (outline : Oe.outline) (view : Ocaml_text.view) (error_manager : Error_indication.manager) =
  let size = if is_debug then 30 else 18 in
  let spacing = 5 in
  let buffer = view#obuffer in
  let color_expander_of_style style =
    Preferences.editor_tag_color_name
      (match style with `LINE -> "lident" | `ELLIPSIS -> "comment")
  in
  let color_expander =
    ref (color_expander_of_style Preferences.preferences#get.Settings_j.editor_code_folding_style) in
  let color_occurrences = `NAME ?? (Preferences.preferences#get.Settings_j.editor_mark_occurrences_bg_color) in
  let tag_highlight = Text_tag.main.fold_highlight in
  let tag_invisible = Text_tag.main.fold_invisible in
  let char_width =
    let desc =
      (* TODO Update on preferences change *)
      Preferences.preferences#get.Settings_t.editor_base_font
      |> GPango.font_description_from_string
    in
    GPango.to_pixels (view#misc#pango_context#get_metrics ~desc ())#approx_digit_width
  in
  let (!!) pos = sprintf "(%d, %d)" pos.line (pos.col + 1) in
  object (self)
    inherit [unit] Margin.widget ()

    (** The margin is refresh pending when it is requested to be drawn but cannot be
        drawn because the buffer has changed and folding points currently
        cached have become invalid. The drawing of the margin is therefore
        postponed until the folding points are back in sync. *)
    val is_refresh_pending = new GUtil.variable false

    val mutable expanders : expander list = []
    val begin_expander_toggled = new begin_expander_toggled()
    val expander_toggled = new expander_toggled()
    val changed = new changed ()
    val mutable signals = []
    val mutable last_left = 0
    val mutable reposition_pending = false

    method scope = Local
    method kind = FOLDING
    method color = "#303030"
    method index = 30
    method size = size

    method is_refresh_pending = is_refresh_pending

    method private schedule_reposition () =
      if not reposition_pending then begin
        reposition_pending <- true;
        Gmisclib.Idle.add begin fun () ->
          reposition_pending <- false;
          let vrect = view#visible_rect in
          let top = Gdk.Rectangle.y vrect in
          let height = Gdk.Rectangle.height vrect in
          expanders |> List.iter (fun ex ->
              if ex#is_valid then
                if ex#is_hidden then ex#misc#hide() else ex#show top last_left height);
        end
      end

    method build ~start ~stop =
      if self#is_visible then
        Prf.register Prf.draw_margin_fold begin fun () ->
          if outline#is_valid (*&& not error_manager#has_errors#get*) then
            try
              if is_refresh_pending#get then begin
                Log.println `DEBUG "BUILD: is_refresh_pending = %b, expanders = %d, outline = %d"
                  is_refresh_pending#get (List.length expanders) (List.length outline#get);
                let methods = ref [] in
                let cleanup () =
                  expanders <-
                    expanders |> List.filter_map (fun ex -> if ex#is_valid then Some ex else None)
                in
                cleanup();
                if outline#get = [] then begin
                  List.iter (fun e -> e#invalidate()) expanders;
                  cleanup();
                  is_refresh_pending#set false;
                end else begin
                  let seen = ref [] in
                  outline#get |> Outline.iter_depth_first begin fun parent node ->
                    try
                      if node.ol_kind = "Method" || node.ol_kind = "Initializer" then methods := node :: !methods
                      else self#upsert_expander seen node;
                    with (Invalid_linechar _) as ex ->
                      Log.println `ERROR "%s" (Printexc.to_string ex);
                      raise ex
                  end None;
                  !methods |> List.iter (self#upsert_expander seen);
                  is_refresh_pending#set false;
                  expanders |> List.iter begin fun ex ->
                    let is_orphan = not (List.mem ex#id !seen) in
                    let new_hash = ex#calculate_hash () in
                    (*Log.println `DEBUG "EXPANDER %d: valid=%b reg=%s hash=%d %d %s"
                      ex#id ex#is_valid (Region.to_string (ex#body, ex#foot))
                      ex#hash new_hash (Region.to_string (ex#folding_point, ex#foot));*)
                    if is_orphan || ex#hash <> new_hash || ex#folding_point#offset = ex#foot#offset then begin
                      Log.println `DEBUG "IVALIDATING EXPANDER %d: %s" ex#id
                        (if ex#hash <> new_hash then "hashes differ" else "empty");
                      ex#invalidate();
                      if not is_orphan then begin
                        is_refresh_pending#set true;
                        Gmisclib.Idle.add (fun () ->
                            self#build ~start:buffer#start_iter ~stop:buffer#end_iter;
                            GtkBase.Widget.queue_draw view#as_widget);
                      end
                    end;
                  end;
                  cleanup();
                end
              end
            with Invalid_linechar (ln, el, cn, cl) ->
              Log.println `WARN "===>> Invalid_linechar (%d/%d, %d/%d) <<===" ln el cn cl ;
              is_refresh_pending#set true
          else
            Log.println `TRACE "Outline is not valid. Skipping draw folds.";
          self#schedule_reposition();
        end ()

    method draw_margin ~view ~drawable ~top ~left ~height ~start ~stop =
      if left <> last_left then begin
        last_left <- left;
        Gmisclib.Idle.add (fun () -> self#build ~start:buffer#start_iter ~stop:buffer#end_iter);
      end

    method private get_iter_at_pos (pos : Merlin_j.pos) =
      let ln = pos.line - 1 in
      if ln < 0 || ln > buffer#end_iter#line then
        raise (Invalid_linechar (pos.line, buffer#end_iter#line, pos.col, -99));
      let iter_line = buffer#get_iter (`LINE ln) in
      let bytes = iter_line#bytes_in_line in
      if pos.col < 0 || pos.col > bytes then
        raise (Invalid_linechar (pos.line, iter_line#line + 1, pos.col, bytes));
      if pos.col = bytes then iter_line#forward_to_line_end
      else iter_line#set_line_index pos.col

    method private upsert_expander seen node =
      if node.ol_kind <> "ClassLets" then
        try
          let start = self#get_iter_at_pos node.ol_start in
          let stop = self#get_iter_at_pos node.ol_stop in
          if stop#line > start#line then begin
            let set_is_def exp =
              exp#set_is_definition
                (node.ol_kind = "Value" && (Oe_config.code_folding_deep_collapse || node.ol_parent <> None)
                 || node.ol_kind = "Method" || node.ol_kind = "Initializer")
            in
            match expanders |> List.find_opt (fun exp -> exp#folding_point#line = start#line) with
            | None ->
                let expander = new expander ~tag_highlight ~tag_invisible ~view () in
                expander#place_marks ~folding_point:start ~foot:stop;
                set_is_def expander;
                expanders <- expander :: expanders;
                expander#connect#after#begin_expand ~callback:(fun nested ->
                    begin_expander_toggled#call (expander, nested)) |> ignore;
                expander#connect#after#toggled ~callback:(fun _ -> expander_toggled#call expander) |> ignore;
                seen := expander#id :: !seen;
            | Some expander ->
                if expander#folding_point#equal start || stop#compare expander#foot > 0 then begin
                  expander#place_marks ~folding_point:start ~foot:stop;
                  set_is_def expander;
                end;
                seen := expander#id :: !seen;
          end
        with
        | (Invalid_linechar _) as ex -> raise ex
        | ex -> Printf.eprintf "%s\n%s\n%d \n%!" node.ol_kind (Printexc.to_string ex) (node.ol_start.line);

    method find_nested_expanders (expander : expander) =
      let all_nested =
        expanders
        |> List.filter (fun exp -> exp#is_valid && expander#body_contains exp#body)
        |> List.filter (fun exp -> exp#id <> expander#id)
      in
      all_nested

    method draw_ellipsis _ =
      match view#get_window `TEXT with
      | Some window ->
          let drawable = Gdk.Cairo.create window in
          set_line_attributes drawable ~width:1 ~style:`SOLID ();
          set_foreground drawable !color_expander;
          let vrect = view#visible_rect in
          let y0 = Gdk.Rectangle.y vrect in
          expanders
          |> List.iter begin fun expander ->
            if expander#is_collapsed && expander#is_visible then
              let start = expander#body in
              let y, height = view#get_line_yrange start in
              let r = view#get_iter_location start in
              let x = Gdk.Rectangle.x r + char_width in
              let x, _ = view#buffer_to_window_coords ~tag:`TEXT ~x ~y in
              let y = y - y0 + 1 + view#pixels_above_lines in
              let height = height - 4 - view#pixels_above_lines in (* do not overlap current line border *)
              let width = height * 8 / 5 in
              begin
                match expander#contains_mark_occurrence with
                | Some (word_count, ref_count, _) when word_count > 0 || ref_count > 0 ->
                    set_foreground drawable color_occurrences;
                    rectangle drawable ~x ~y ~filled:true ~width ~height ();
                    set_foreground drawable !color_expander;
                | _ -> ()
              end;
              rectangle drawable ~x ~y ~filled:false ~width ~height ();
              let h3 = height / 3 in
              let x = x + width / 2 in
              let y = y + h3 + h3 in
              dot |> List.map (fun (xd, yd) -> x + xd - h3, y + yd) |> polygon drawable ~filled:true;
              dot |> List.map (fun (xd, yd) -> x + xd,      y + yd) |> polygon drawable ~filled:true;
              dot |> List.map (fun (xd, yd) -> x + xd + h3, y + yd) |> polygon drawable ~filled:true;
          end;
          false
      | _ -> false

    method draw_fold_line _ =
      match view#get_window `TEXT with
      | Some window ->
          let drawable = Gdk.Cairo.create window in
          set_line_attributes drawable ~width:1 ~style:`ON_OFF_DASH ();
          set_foreground drawable !color_expander;
          let vrect = view#visible_rect in
          let y0 = Gdk.Rectangle.y vrect in
          let width = Gdk.Rectangle.width vrect in
          let p = 3 in
          let p2 = 2 * p in
          let format_fold_counts matched_str ref_count word_count =
            match ref_count, word_count with
            | 0, 0 -> ""
            | r, 0 -> Printf.sprintf "%d  ref" r
            | 0, w -> Printf.sprintf "%s  %d" matched_str w
            | r, w when r = w -> Printf.sprintf "%d  ref" r
            | r, w -> Printf.sprintf "%s  %d  ·  %d  ref" matched_str w r
          in
          expanders
          |> List.iter begin fun expander ->
            if expander#is_collapsed && expander#is_visible then
              let start = expander#body in
              let y, height = view#get_line_yrange start in
              let y = y + height - y0 + 1 + view#pixels_above_lines in
              line drawable 0 y width y;
              match expander#contains_mark_occurrence with
              | Some (word_count, ref_count, matched_str) when word_count > 0 || ref_count > 0 ->
                  set_line_attributes drawable ~width:1 ~style:`SOLID ();
                  set_foreground_a drawable color_occurrences 0.65;
                  let layout = Cairo_pango.create_layout drawable in
                  Pango.Layout.set_font_description layout !font_desc;
                  Pango.Layout.set_text layout (format_fold_counts matched_str ref_count word_count);
                  let w, h = Pango.Layout.get_pixel_size layout in
                  let w = w + p2 in
                  let h = h + p2 in
                  let x = width - w - 30 in
                  let y = y - h - p in
                  rectangle drawable ~x ~y ~filled:true ~width:w ~height:h ();
                  if ref_count > 0 then begin
                    set_foreground drawable (?? Oe_config.ref_border_color);
                    rectangle drawable ~x ~y ~filled:false ~width:w ~height:h ();
                  end;
                  Cairo.move_to drawable (float (x + p)) (float (y + p));
                  set_foreground drawable !color_expander;
                  Cairo_pango.show_layout drawable layout;
                  set_line_attributes drawable ~width:1 ~style:`ON_OFF_DASH ();
              | _ -> ()
          end;
          false
      | _ -> false

    method iter_expanders func = List.iter func expanders

    method find_expander iter =
      expanders |> List.find_opt (fun exp -> exp#contains iter)

    method private connect_signals () =
      self#disconnect_signals ();
      let callback =
        match Preferences.preferences#get.Settings_j.editor_code_folding_style with
        | `LINE -> self#draw_fold_line
        | `ELLIPSIS -> self#draw_ellipsis
      in
      signals <- [
        `VIEW (view#misc#connect#after#draw ~callback);
        `BUFFER (buffer#connect#mark_set ~callback:begin fun _ mark ->
            match GtkText.Mark.get_name mark with
            | Some "insert" ->
                expanders
                |> List.iter begin fun exp ->
                  if exp#is_collapsed then begin
                    let iter = buffer#get_iter `INSERT in
                    if iter#line > exp#body#line && exp#body_contains iter
                    then exp#expand_node ?transition:(Some true) ()
                  end
                end
            | _ -> ()
          end);
      ]

    method private disconnect_signals () =
      signals |> List.iter (function
          | `VIEW sign -> GtkSignal.disconnect view#as_view sign
          | `BUFFER sign -> GtkSignal.disconnect buffer#as_buffer sign);
      signals <- [];

    method enable () =
      self#set_is_visible true;
      self#connect_signals();
      is_refresh_pending#set true

    method disable () =
      self#set_is_visible false;
      expanders |> List.iter (fun exp -> exp#expand_node ?transition:(Some false) ());
      expanders |> List.iter (fun exp -> exp#invalidate());
      expanders <- [];
      is_refresh_pending#set false;
      self#disconnect_signals();

    method private configure is_enabled =
      if is_enabled then self#enable() else self#disable()

    method connect = new margin_signals ~begin_expander_toggled ~expander_toggled ~changed

    initializer
      self#set_is_visible Preferences.preferences#get.Settings_j.editor_code_folding_enabled;
      let set_pref pref =
        color_expander := color_expander_of_style pref.Settings_j.editor_code_folding_style;
        self#configure pref.Settings_j.editor_code_folding_enabled;
        if pref.Settings_j.editor_code_folding_enabled then begin
          expanders |> List.iter (fun exp -> exp#update_highlight ());
          GtkBase.Widget.queue_draw view#as_widget;
        end;
        let font = Pango.Font.from_string pref.Settings_j.editor_completion_font in
        Pango.Font.set_size font (max Pango.scale (Pango.Font.get_size font - 2 * Pango.scale));
        font_desc := font
      in
      set_pref Preferences.preferences#get;
      let sig_pref = Preferences.preferences#connect#changed ~callback:set_pref in
      view#misc#connect#destroy ~callback:(fun () -> Preferences.preferences#connect#disconnect sig_pref) |> ignore;
      self#connect#expander_toggled ~callback:(fun _ -> is_refresh_pending#set true) |> ignore;
      outline#connect#changes ~callback:begin fun _ ->
        if self#is_visible then begin
          is_refresh_pending#set true;
          self#build ~start:buffer#start_iter ~stop:buffer#end_iter;
          GtkBase.Widget.queue_draw view#as_widget;
          Log.println `TRACE "CHANGES";
        end
      end |> ignore;
      if is_debug then
        is_refresh_pending#connect#changed ~callback:begin fun value ->
          Log.println `DEBUG "is_refresh_pending <- %b" value;
        end |> ignore;
      self#configure self#is_visible;
  end

and begin_expander_toggled () = object inherit [expander * expander list ref] signal () end
and expander_toggled () = object inherit [expander] signal () end
and changed () = object inherit [unit] signal () end
and margin_signals ~begin_expander_toggled ~expander_toggled ~changed =
  object
    inherit ml_signals [begin_expander_toggled#disconnect; expander_toggled#disconnect; changed#disconnect]
    method begin_expander_toggled = begin_expander_toggled#connect ~after
    method expander_toggled = expander_toggled#connect ~after
    method changed = changed#connect ~after
  end

let pages : (int * margin_fold) list ref = ref []

let init_page (page : Editor_page.page) =
  try
    page#margin_manager#get FOLDING
    |> begin function
    | None ->
        let outline = page#outline in
        let margin = new margin_fold outline page#ocaml_view page#error_manager in
        page#margin_manager#add (margin :> Margin.margin);
        (*margin#connect#changed ~callback:(fun () ->
            GtkBase.Widget.queue_draw page#view#as_widget
          ) |> ignore;*)
        margin#connect#begin_expander_toggled ~callback:(fun (expander, nested) ->
            nested := margin#find_nested_expanders expander) |> ignore;
        margin#connect#after#expander_toggled ~callback:begin fun exp ->
          page#margin_manager#build ();
          Gmisclib.Idle.add (fun () -> GtkBase.Widget.queue_draw page#view#as_widget)
        end |> ignore;
        page#misc#connect#destroy ~callback:begin fun () ->
          pages := List.filter begin fun (oid, margin) ->
              page#margin_manager#remove (margin :> Margin.margin);
              oid <> page#misc#get_oid
            end !pages
        end |> ignore;
        pages := (page#misc#get_oid, margin) :: !pages;
        (* Highlight expanders that contain marked occurrences *)
        page#mark_occurrences_manager#connect#mark_set ~callback:begin fun () ->
          margin#iter_expanders begin fun exp ->
            exp#set_contains_mark_occurrence None;
            if not exp#is_expanded then
              exp#set_contains_mark_occurrence
                begin
                  let wc, word =
                    let marks =
                      page#mark_occurrences_manager#words
                      |> List.filter (fun (m1, _) -> exp#body_contains (page#buffer#get_iter_at_mark m1))
                    in
                    match marks with
                    | [] -> 0, ""
                    | (m1, m2) :: _ ->
                        List.length marks,
                        page#buffer#get_text
                          ~start:(page#buffer#get_iter_at_mark m1)
                          ~stop:(page#buffer#get_iter_at_mark m2) ()
                  in
                  let rc =
                    let marks =
                      page#mark_occurrences_manager#refs
                      |> List.filter (fun (m1, _) -> exp#body_contains (page#buffer#get_iter_at_mark m1))
                    in
                    match marks with
                    | [] -> 0
                    | _ :: _ -> List.length marks
                  in
                  Some (wc, rc, word)
                end
          end
        end |> ignore;
        (* Remove highlights from all expanders when there are no marked occurrences *)
        (*page#view#mark_occurrences_manager#connect#mark_set ~callback:begin fun () ->
          match page#view#mark_occurrences_manager#words with
          | [] -> GtkBase.Widget.queue_draw page#view#as_widget
          | _ -> ()
          end |> ignore;*)
        (* Disable while page is loading. *)
        page#connect#load ~callback:begin
          let old_is_visible = ref margin#is_visible in
          function
          | `Begin ->
              old_is_visible := margin#is_visible;
              margin#disable()
          | `End when !old_is_visible ->
              margin#enable();
              page#margin_manager#build ~call:__FUNCTION__ ();
              GtkBase.Widget.queue_draw page#view#as_widget;
          | _ -> ()
        end |> ignore;
    | _ -> ()
    end
  with ex ->
    Printf.eprintf "File \"margin_fold.ml\": %s\n%s\n%!" (Printexc.to_string ex) (Printexc.get_backtrace())

let iter_page_expanders (page : Editor_page.page) callback =
  match !pages |> List.assoc_opt page#misc#get_oid with
  | Some margin ->
      let old = !enable_transition in
      enable_transition := false;
      margin#iter_expanders callback;
      Gmisclib.Idle.add ~prio:200 begin fun () ->
        margin#is_refresh_pending#set true;
        page#margin_manager#build(); GtkBase.Widget.queue_draw page#view#as_widget;
        enable_transition := old
      end
  | _ -> ()

let collapse_to_definitions (page : Editor_page.page) =
  iter_page_expanders page (fun exp -> if exp#is_definition then exp#collapse ());
  Gmisclib.Idle.add ~prio:300 (fun () -> page#view#scroll_aligned (page#view#buffer#get_iter `INSERT))

let expand_all (page : Editor_page.page) =
  iter_page_expanders page (fun exp -> exp#expand_node());
  Gmisclib.Idle.add ~prio:300 (fun () -> page#view#scroll_aligned (page#view#buffer#get_iter `INSERT))

let toggle_current_fold (page : Editor_page.page) =
  match !pages |> List.assoc_opt page#misc#get_oid with
  | Some margin ->
      margin#find_expander (page#buffer#get_iter `INSERT)
      |> Option.iter (fun exp ->
          if exp#is_expanded then exp#collapse() else exp#expand_node ?transition:(Some true) ())
  | _ -> ()

let init_editor editor =
  editor#connect#add_page ~callback:init_page |> ignore
(*  editor#connect#remove_page ~callback:begin fun page ->
    pages := List.filter begin fun (oid, margin) ->
        page#view#margin#remove (margin :> Margin.margin);
        oid <> page#misc#get_oid
      end !pages
    end |> ignore*)
