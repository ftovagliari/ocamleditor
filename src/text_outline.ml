open Preferences
open Cairo_drawable

let draw view (drawable : Gdk.cairo) metrics approx_char_width hadjust y0 bounds =
  let buffer = view#tbuffer in
  let (start, stop), color, line_width =
    match bounds with
    | `Ref x -> x, ?? Oe_config.ref_border_color, 1
    | `Word x -> x, ?? Oe_config.word_border_color, 0
    | `Delim x -> x, Preferences.editor_tag_color_name Text_tag.Name.matching_delim, 2
  in
  match buffer#get_iter_at_mark_opt (`MARK start) with
  | Some start_iter when not (start_iter#has_tag (Text_tag.main.Text_tag.fold_invisible))->
      begin
        match buffer#get_iter_at_mark_opt (`MARK stop) with
        | Some stop_iter when start_iter#compare stop_iter < 0 ->
            let rect_start = view#get_iter_location start_iter in
            let rect_stop = view#get_iter_location stop_iter in

            let x = Gdk.Rectangle.x rect_start - hadjust - 1 - view#left_margin in (* +/-1 is to avoid hiding the cursor *)
            let y = Gdk.Rectangle.y rect_start - y0 - line_width in
            let width = (Gdk.Rectangle.x rect_stop) - (Gdk.Rectangle.x rect_start) + 1 + line_width in
            let height = (metrics#ascent + metrics#descent) / Pango.scale + line_width in

            if width > 0 then begin
              set_foreground drawable color;
              set_line_attributes drawable ~width:line_width ();
              rectangle drawable ~x ~y ~width ~height ();
            end
        | _ -> ()
      end
  | _ -> ()
