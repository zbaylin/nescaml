open Std
open Tsdl
module Logger = (val Logs.src_log @@ Logs.Src.create "ocamlnes")

let create_window ~gl:(major, minor) =
  let open Result_ext.Let in
  let attrs = Tsdl.Sdl.Window.(opengl + resizable) in
  let title = "Nescaml" in
  let* () =
    Sdl.gl_set_attribute Sdl.Gl.context_profile_mask Sdl.Gl.context_profile_core
  in
  let* () = Sdl.gl_set_attribute Sdl.Gl.context_major_version major in
  let* () = Sdl.gl_set_attribute Sdl.Gl.context_minor_version minor in
  let* () = Sdl.gl_set_attribute Sdl.Gl.doublebuffer 1 in
  let* window = Sdl.create_window ~w:640 ~h:480 title attrs in
  let* ctx = Sdl.gl_create_context window in
  let+ () = Sdl.gl_make_current window ctx in
  (window, ctx)

let main () =
  let open Result_ext.Let in
  let* () = Sdl.init Sdl.Init.video in
  let* _, _ = create_window ~gl:(3, 0) in
  let () =
    while true do
      ()
    done
  in
  Ok ()

let m env =
  let open Result_ext.Let in
  Logs.set_reporter @@ Logs_fmt.reporter ();
  Logs.set_level ~all:true (Some Debug);
  let path = Eio.Path.(env#fs / "mario.nes") in
  let ba = Eio.Path.with_open_in path Byte_array.read_file in
  let* rom = Ines.Rom.make ba in
  Logger.info (fun m -> m "Loaded ROM %a" Ines.Rom.pp_dump rom);
  let path = Eio.Path.(env#fs / "assets" / "fonts" / "unifont.pcf") in
  let ba = Eio.Path.with_open_in path Byte_array.read_file in
  let* font = Pcf.from_byte_array ba in
  Logger.info (fun m -> m "Loaded font %a" Pcf.pp_dump font);
  let* z_glyph = Pcf.glyph_of_uchar font (Uchar.of_char 'Z') in
  Logger.info (fun m -> m "%a" Pcf.Glyph.pp_dump z_glyph);
  let* a_glyph = Pcf.glyph_of_uchar font (Uchar.of_char 'a') in
  Logger.info (fun m -> m "%a" Pcf.Glyph.pp_dump a_glyph);
  let* c_glyph = Pcf.glyph_of_uchar font (Uchar.of_char 'c') in
  Logger.info (fun m -> m "%a" Pcf.Glyph.pp_dump c_glyph);
  let+ h_glyph = Pcf.glyph_of_uchar font (Uchar.of_char 'y') in
  Logger.info (fun m -> m "%a" Pcf.Glyph.pp_dump h_glyph)

let () =
  ignore main;
  Eio_main.run (fun env ->
      m env |> function
      | Ok () -> ()
      | Error (#Pcf.error as error) ->
          Logger.err (fun m -> m "PCF: %a" Pcf.pp_error error)
      | Error (`Invalid_constant _) -> ())
