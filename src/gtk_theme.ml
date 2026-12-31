let getenv_nonempty name =
  match Sys.getenv_opt name with
  | Some v when v <> "" -> Some v
  | _ -> None

let xdg_data_home () =
  match getenv_nonempty "XDG_DATA_HOME" with
  | Some v -> v
  | None ->
      (match getenv_nonempty "HOME" with
       | Some h -> Filename.concat h ".local/share"
       | None -> "")

let theme_search_dirs () =
  let legacy =
    match getenv_nonempty "HOME" with
    | Some h -> [Filename.concat h ".themes"]
    | None -> []
  in
  let xdg_user =
    let base = xdg_data_home () in
    if base = "" then [] else [Filename.concat base "themes"]
  in
  let xdg_data =
    let raw =
      match getenv_nonempty "XDG_DATA_DIRS" with
      | Some v -> v
      | None -> "/usr/local/share:/usr/share"
    in
    String.split_on_char ':' raw
    |> List.filter (fun d -> d <> "")
    |> List.map (fun d -> Filename.concat d "themes")
  in
  let system_dirs = ["/usr/share/themes"] in
  legacy @ xdg_user @ xdg_data @ system_dirs

let is_gtk3_theme dir =
  Sys.file_exists (Filename.concat dir "gtk-3.0/gtk.css")

let get_installed_themes () =
  let acc = ref [] in
  theme_search_dirs ()
  |> List.iter begin fun base ->
    if Sys.file_exists base && Sys.is_directory base then
      Array.iter begin fun entry ->
        let full = Filename.concat base entry in
        if Sys.file_exists full && Sys.is_directory full && is_gtk3_theme full
        then
          if not (List.mem entry !acc) then acc := entry :: !acc
      end (Sys.readdir base)
  end;
  List.sort String.compare !acc

let get_current_theme () =
  match Sys.getenv_opt "GTK_THEME" with
  | Some theme -> theme
  | _ ->
      let settings = GSettings.get_default () in
      GSettings.theme_name settings

let set_theme name =
  let settings = GSettings.get_default () in
  GSettings.set_theme_name settings name


