open Std
module Logger = (val Logs.src_log @@ Logs.Src.create "pcf")

module Consts = struct
  let pcf_const : char iarray = [| Char.chr 1; 'f'; 'c'; 'p' |]
end

module Type = struct
  type t =
    | Properties
    | Accelerators
    | Metrics
    | Bitmaps
    | Ink_metrics
    | Bdf_encodings
    | Swidths
    | Glyph_names
    | Bdf_accelerators

  (* TODO: I don't like polymorphic equality, but I also don't want to pull in a ppx (yet) *)
  let equals : t -> t -> bool = Stdlib.( = )

  let pp_dump =
    Fmt.using
      (function
        | Properties -> "Properties"
        | Accelerators -> "Accelerators"
        | Metrics -> "Metrics"
        | Bitmaps -> "Bitmaps"
        | Ink_metrics -> "Ink_metrics"
        | Bdf_encodings -> "Bdf_encodings"
        | Swidths -> "Swidths"
        | Glyph_names -> "Glyph_names"
        | Bdf_accelerators -> "Bdf_accelerators")
      Fmt.string

  let parser =
    let open Eio.Buf_read.Syntax in
    let+ i = Eio.Buf_read.LE.uint32 in
    match Int32.to_int i with
    | 0x01 -> Properties
    | 0x02 -> Accelerators
    | 0x04 -> Metrics
    | 0x08 -> Bitmaps
    | 0x10 -> Ink_metrics
    | 0x20 -> Bdf_encodings
    | 0x40 -> Swidths
    | 0x80 -> Glyph_names
    | 0x100 -> Bdf_accelerators
    | _ -> raise @@ Failure "invalid PCF type"
end

module Format = struct
  type t = Default | Ink_bounds | Accel_w_inkbounds | Compressed_metrics
  type modifier = Glyph_pad of int | Byte | Bit | Scan_unit of int

  let glyph_pad_mask = 3
  let byte_mask = 1 lsl 2
  let bit_mask = 1 lsl 3
  let scan_unit_mask = 3 lsl 4

  let pp_dump_modifier fmt =
   (function
   | Glyph_pad i -> Fmt.pf fmt "Glyph_pad %d" i
   | Byte -> Fmt.pf fmt "Byte"
   | Bit -> Fmt.pf fmt "Bit"
   | Scan_unit i -> Fmt.pf fmt "Scan_unit %d" i)

  let pp_dump =
    Fmt.using
      (function
        | Default -> "Default"
        | Ink_bounds -> "Ink_bounds"
        | Accel_w_inkbounds -> "Accel_w_inkbounds"
        | Compressed_metrics -> "Compressed_metrics")
      Fmt.string

  let parser typ =
    let open Eio.Buf_read.Syntax in
    let+ i = Eio.Buf_read.LE.uint32 in
    let i = Int32.to_int i in
    let modifiers =
      (let glyph_pad = i land glyph_pad_mask in
       if not (Int.equal glyph_pad 0) then [ Glyph_pad glyph_pad ] else [])
      |> fun l ->
      (if Int.equal (i land byte_mask) byte_mask then Byte :: l else l)
      |> fun l ->
      (if Int.equal (i land bit_mask) bit_mask then Bit :: l else l) |> fun l ->
      let scan_unit = i land scan_unit_mask in
      if not (Int.equal scan_unit 0) then Scan_unit (scan_unit lsr 4) :: l
      else l
    in
    let format =
      match (i lsr 8, typ) with
      | 0x0, _ -> Default
      | 0x2, _ -> Ink_bounds
      | 0x1, (Type.Metrics | Type.Ink_metrics) -> Compressed_metrics
      | 0x1, _ -> Accel_w_inkbounds
      | _ -> raise @@ Failure "Invalid PCF format"
    in
    (format, modifiers)

  let i32_parser modifiers =
    if List.exists (function Byte -> true | _ -> false) modifiers then (
      Logs.debug (fun m -> m "Using big endian uint32 parser");
      Eio.Buf_read.BE.uint32)
    else (
      Logs.debug (fun m -> m "Using little endian uint32 parser");
      Eio.Buf_read.LE.uint32)

  let i16_parser modifiers =
    if List.exists (function Byte -> true | _ -> false) modifiers then (
      Logs.debug (fun m -> m "Using big endian uint16 parser");
      Eio.Buf_read.BE.uint16)
    else (
      Logs.debug (fun m -> m "Using little endian uint16 parser");
      Eio.Buf_read.LE.uint16)
end

module Toc_entry = struct
  type t = {
    typ : Type.t;
    format : Format.t;
    format_modifiers : Format.modifier list;
    size : int;
    offset : int;
  }

  let pp_dump =
    Fmt.Dump.(
      record
        [
          field "typ" (fun t -> t.typ) Type.pp_dump;
          field "format" (fun t -> t.format) Format.pp_dump;
          field "format_modifiers" (fun t -> t.format_modifiers)
          @@ list Format.pp_dump_modifier;
          field "size" (fun t -> t.size) Fmt.int;
          field "offset" (fun t -> t.offset) Fmt.int;
        ])

  let parser =
    let open Eio.Buf_read.Syntax in
    let* typ = Type.parser in
    let* format, format_modifiers = Format.parser typ in
    let* size = Eio.Buf_read.LE.uint32 in
    let+ offset = Eio.Buf_read.LE.uint32 in
    {
      typ;
      format;
      format_modifiers;
      size = Int32.to_int size;
      offset = Int32.to_int offset;
    }
end

module Header = struct
  type t = Toc_entry.t list

  let parser =
    let open Eio.Buf_read.Syntax in
    let open Buf_read_ext in
    let* () = const_iarray Eio.Buf_read.char Consts.pcf_const in
    let* num_entries = Eio.Buf_read.LE.uint32 in
    let num_entries = Int32.to_int num_entries in
    n Toc_entry.parser num_entries

  let pp_dump = Fmt.Dump.(list Toc_entry.pp_dump)
end

module Metric = struct
  type t = {
    left_side_bearing : int;
    right_side_bearing : int;
    character_width : int;
    character_ascent : int;
    character_descent : int;
  }

  let pp_dump =
    Fmt.Dump.(
      record
        [
          field "left_side_bearing" (fun t -> t.left_side_bearing) Fmt.int;
          field "right_side_bearing" (fun t -> t.right_side_bearing) Fmt.int;
          field "character_width" (fun t -> t.character_width) Fmt.int;
          field "character_ascent" (fun t -> t.character_ascent) Fmt.int;
          field "character_descent" (fun t -> t.character_descent) Fmt.int;
        ])

  let compressed_offset = 0x80

  let compressed_parser =
    let open Eio.Buf_read.Syntax in
    let* left_side_bearing = Eio.Buf_read.uint8 in
    let* right_side_bearing = Eio.Buf_read.uint8 in
    let* character_width = Eio.Buf_read.uint8 in
    let* character_ascent = Eio.Buf_read.uint8 in
    let+ character_descent = Eio.Buf_read.uint8 in
    {
      left_side_bearing = left_side_bearing - compressed_offset;
      right_side_bearing = right_side_bearing - compressed_offset;
      character_width = character_width - compressed_offset;
      character_ascent = character_ascent - compressed_offset;
      character_descent = character_descent - compressed_offset;
    }

  let uncompressed_parser i16_parser =
    let open Eio.Buf_read.Syntax in
    let* left_side_bearing = i16_parser in
    let* right_side_bearing = i16_parser in
    let* character_width = i16_parser in
    let* character_ascent = i16_parser in
    let+ character_descent = i16_parser in
    {
      left_side_bearing;
      right_side_bearing;
      character_width;
      character_ascent;
      character_descent;
    }
end

module Property = struct
  type desc = { name_offset : int; is_string : bool; value_or_offset : int }

  let desc_parser i32_parser =
    let open Eio.Buf_read.Syntax in
    let* name_offset = i32_parser in
    let* is_string_u8 = Eio.Buf_read.uint8 in
    let+ value_or_offset = i32_parser in
    {
      name_offset = Int32.to_int name_offset;
      is_string = not (Int.equal is_string_u8 0);
      value_or_offset = Int32.to_int value_or_offset;
    }

  type t = String of string | Int of int

  let pp_dump fmt = function
    | String str -> Fmt.pf fmt "String %a" Fmt.Dump.string str
    | Int i -> Fmt.pf fmt "Int %d" i
end

module Glyph = struct
  type t = { metric : Metric.t; bitmap : Byte_array.Dim_2.t }

  let pp_dump_bitmap =
    Fmt.vbox (fun fmt bitmap ->
        let height = Byte_array.Dim_2.height bitmap in
        for row = 0 to height - 1 do
          for col = 0 to Byte_array.Dim_2.width bitmap - 1 do
            (Fmt_ext.char_bitmap
               ~zero:(fun fmt () -> Fmt.string fmt "\u{2591}")
               ~one:(fun fmt () -> Fmt.string fmt "\u{2588}"))
              fmt
              (Byte_array.Dim_2.get bitmap row col)
          done;
          if not @@ Int.equal row (height - 1) then Fmt.cut fmt ()
        done)

  let pp_dump =
    Fmt.Dump.(
      record
        [
          field "metric" (fun t -> t.metric) Metric.pp_dump;
          field "pp_dump_bitmap" (fun t -> t.bitmap) pp_dump_bitmap;
        ])
end

module type TABLE = sig
  val typ : Type.t

  type t

  val parser : t Eio.Buf_read.parser
end

module Bitmap_table = struct
  let typ = Type.Bitmaps

  type t = {
    format : Format.t;
    format_modifiers : Format.modifier list;
    glyph_count : int;
    glyph_pad : int;
    offsets : int iarray;
    data : Byte_array.t;
  }

  let pp_dump =
    Fmt.Dump.(
      record
        [
          field "format" (fun t -> t.format) Format.pp_dump;
          field "format_modifiers" (fun t -> t.format_modifiers)
          @@ list Format.pp_dump_modifier;
          field "glyph_count" (fun t -> t.glyph_count) Fmt.int;
          field "glyph_pad" (fun t -> t.glyph_pad) Fmt.int;
          field "offsets" (fun t -> t.offsets) Fmt_ext.opaque;
          field "data" (fun t -> t.data) Fmt_ext.opaque;
        ])

  let parser =
    let open Eio.Buf_read.Syntax in
    let* format, format_modifiers = Format.parser Bitmaps in
    (match format with
    | Default -> ()
    | _ -> raise @@ Failure "Bitmap format must be Default");
    let i32_parser = Format.i32_parser format_modifiers in
    let* glyph_count = i32_parser in
    let* offsets =
      Eio_ext.Buf_read_ext.n_iarray (Int32.to_int glyph_count)
        (let+ i = i32_parser in
         Int32.to_int i)
    in
    let* bitmap_sizes =
      Eio_ext.Buf_read_ext.n_iarray 4
        (let+ i = i32_parser in
         Int32.to_int i)
    in
    let glyph_pad =
      List.find_map
        (function Format.Glyph_pad i -> Some i | _ -> None)
        format_modifiers
      |> Option.value ~default:0
    in
    let size = Iarray.get bitmap_sizes glyph_pad in
    Logger.debug (fun m -> m "Bitmap data is of size %d" size);
    let+ data =
      Eio_ext.Buf_read_ext.from_init (Byte_array.init size)
        Eio.Buf_read.any_char
    in
    {
      format;
      format_modifiers;
      glyph_pad;
      glyph_count = Int32.to_int glyph_count;
      offsets;
      data;
    }

  let get t metric encoding =
    let offset = Iarray.get t.offsets encoding in
    let size = Byte_array.length t.data / t.glyph_count in
    let sub = Byte_array.sub t.data offset size in
    let row_padding = 8 lsl t.glyph_pad in
    let width_bits = metric.Metric.character_width in
    let padding_bits =
      let n = width_bits mod row_padding in
      if Int.equal n 0 then 0 else row_padding - n
    in
    let bytes_per_row = (width_bits + padding_bits) lsr 3 in
    Logger.debug (fun m -> m "Width bits is %d" width_bits);
    if Int.equal (size mod bytes_per_row) 0 then (
      let height = size / bytes_per_row in
      Logger.debug (fun m ->
          m "Bytes per row is %d, height is %d" bytes_per_row height);
      Ok (Byte_array.Dim_2.of_dim1 ~width:bytes_per_row ~height sub))
    else Error (`Bitmap_data_unaligned (size, bytes_per_row))
end

module Encoding_table = struct
  let typ = Type.Bdf_encodings

  type t = {
    format : Format.t;
    format_modifiers : Format.modifier list;
    min_char : int;
    max_char : int;
    min_byte : int;
    max_byte : int;
    default_char : int;
    glyph_indices :
      (int, Bigarray.int16_unsigned_elt, Bigarray.c_layout) Bigarray.Array1.t;
  }

  let pp_dump =
    Fmt.Dump.(
      record
        [
          field "format" (fun t -> t.format) Format.pp_dump;
          field "format_modifiers" (fun t -> t.format_modifiers)
          @@ list Format.pp_dump_modifier;
          field "min_char" (fun t -> t.min_char) Fmt.int;
          field "max_char" (fun t -> t.max_char) Fmt.int;
          field "min_byte" (fun t -> t.min_byte) Fmt.int;
          field "max_byte" (fun t -> t.max_byte) Fmt.int;
          field "default_char" (fun t -> t.default_char) Fmt.int;
          field "glyph_indices" (fun t -> t.glyph_indices) Fmt_ext.opaque;
        ])

  let parser =
    let open Eio.Buf_read.Syntax in
    let* format, format_modifiers = Format.parser Bdf_encodings in
    (match format with
    | Default -> ()
    | _ -> raise @@ Failure "Bitmap format must be Default");
    let i16_parser = Format.i16_parser format_modifiers in
    let* min_char = i16_parser in
    let* max_char = i16_parser in
    let* min_byte = i16_parser in
    let* max_byte = i16_parser in
    let* default_char = i16_parser in
    let size = (max_char - min_char + 1) * (max_byte - min_byte + 1) in
    Logger.debug (fun m -> m "Glyph indices is of size %d" size);
    let+ glyph_indices =
      Eio_ext.Buf_read_ext.from_init
        (Bigarray.Array1.init Bigarray.int16_unsigned Bigarray.c_layout size)
        i16_parser
    in
    {
      format;
      format_modifiers;
      min_char;
      max_char;
      min_byte;
      max_byte;
      default_char;
      glyph_indices;
    }

  let lookup t encoding =
    let low = encoding land 0xFF in
    let high = (encoding lsr 8) land 0xFF in
    let index, ret =
      if
        encoding > 0xFFFF || high < t.min_byte || high > t.max_byte
        || low < t.min_char || low > t.max_char
      then (t.default_char, fun r -> Error r)
      else
        ( ((high - t.min_byte) * (t.max_char - t.min_char + 1))
          + low - t.min_char,
          fun r -> Ok r )
    in
    ret (Bigarray.Array1.get t.glyph_indices index)
end

module Metric_table = struct
  let typ = Type.Metrics

  type t = {
    format : Format.t;
    format_modifiers : Format.modifier list;
    metrics : Metric.t iarray;
  }

  let parser =
    let open Eio.Buf_read.Syntax in
    let* format, format_modifiers = Format.parser Metrics in
    let compressed =
      match format with
      | Default -> false
      | Compressed_metrics -> true
      | _ ->
          raise
          @@ Failure
               "Bitmap format must be either Default or Compressed_metrics"
    in
    let+ metrics =
      if compressed then (
        Logger.debug (fun m -> m "Metrics are compressed");
        let i16_parser = Format.i16_parser format_modifiers in
        let* size = i16_parser in
        Eio_ext.Buf_read_ext.n_iarray size Metric.compressed_parser)
      else (
        Logger.debug (fun m -> m "Metrics are uncompressed");
        let i32_parser = Format.i32_parser format_modifiers in
        let* size = i32_parser in
        let size = Int32.to_int size in
        Eio_ext.Buf_read_ext.n_iarray size
          (Metric.uncompressed_parser
             (let+ i = i32_parser in
              Int32.to_int i)))
    in
    { format; format_modifiers; metrics }

  let pp_dump =
    Fmt.Dump.(
      record
        [
          field "format" (fun t -> t.format) Format.pp_dump;
          field "format_modifiers" (fun t -> t.format_modifiers)
          @@ list Format.pp_dump_modifier;
          field "metrics" (fun t -> t.metrics) Fmt_ext.opaque;
        ])
end

module Property_table = struct
  let typ = Type.Properties

  type t = {
    format : Format.t;
    format_modifiers : Format.modifier list;
    properties : Property.t Map_ext.String_map.t;
  }

  let parser =
    let open Eio.Buf_read.Syntax in
    let* format, format_modifiers = Format.parser Properties in
    (match format with
    | Default -> ()
    | _ -> raise @@ Failure "Bitmap format must be Default");
    let i32_parser = Format.i32_parser format_modifiers in
    let* props_size = i32_parser in
    let props_size = Int32.to_int props_size in
    let* props =
      Eio_ext.Buf_read_ext.n_iarray props_size (Property.desc_parser i32_parser)
    in
    let* () =
      Eio.Buf_read.skip
        (let n = props_size land 3 in
         if Int.equal (props_size land 3) 0 then 0 else 4 - n)
    in
    let* strings_size = i32_parser in
    let strings_size = Int32.to_int strings_size in
    let+ strings =
      Buf_read_ext.from_init
        (Byte_array.init strings_size)
        Eio.Buf_read.any_char
    in
    let properties =
      Iarray.fold_left
        (fun acc desc ->
          let name =
            let sub =
              Byte_array.sub strings desc.Property.name_offset
                (strings_size - desc.name_offset)
            in
            Eio_ext.Buf_read_ext.null_terminated_string
              (Byte_array.to_buf_read sub)
          in
          let prop =
            if desc.is_string then
              let sub =
                Byte_array.sub strings desc.value_or_offset
                  (strings_size - desc.value_or_offset)
              in
              let str =
                Eio_ext.Buf_read_ext.null_terminated_string
                  (Byte_array.to_buf_read sub)
              in
              Property.String str
            else Property.Int desc.value_or_offset
          in
          Map_ext.String_map.add name prop acc)
        Map_ext.String_map.empty props
    in
    { format; format_modifiers; properties }

  let pp_dump =
    Fmt.Dump.(
      record
        [
          field "format" (fun t -> t.format) Format.pp_dump;
          field "format_modifiers" (fun t -> t.format_modifiers)
          @@ list Format.pp_dump_modifier;
          field "properties" (fun t -> t.properties)
          @@ Map_ext.String_map.pp_dump Property.pp_dump;
        ])
end

type t = {
  bitmap_table : Bitmap_table.t;
  encoding_table : Encoding_table.t;
  metric_table : Metric_table.t;
  property_table : Property_table.t;
}

let pp_dump =
  Fmt.Dump.(
    record
      [
        field "bitmap_table" (fun t -> t.bitmap_table) Bitmap_table.pp_dump;
        field "encoding_table"
          (fun t -> t.encoding_table)
          Encoding_table.pp_dump;
        field "metric_table" (fun t -> t.metric_table) Metric_table.pp_dump;
        field "property_table"
          (fun t -> t.property_table)
          Property_table.pp_dump;
      ])

type error =
  [ `Table_not_found of Type.t
  | `Invalid_table of Type.t * string
  | `Invalid_header of string
  | `Bitmap_data_unaligned of int * int
  | `Not_found of Type.t * int ]

let pp_error fmt = function
  | `Table_not_found typ ->
      Fmt.pf fmt "table not found; typ=%a" Type.pp_dump typ
  | `Invalid_table (typ, msg) ->
      Fmt.pf fmt "invalid table: %s; typ=%a" msg Type.pp_dump typ
  | `Invalid_header msg -> Fmt.pf fmt "invalid header: %s" msg
  | `Bitmap_data_unaligned (size, width) ->
      Fmt.pf fmt "bitmap data unaligned; size=%d, width=%d" size width
  | `Not_found (typ, glyph_index) ->
      Fmt.pf fmt "glyph index %d not found in %a table" glyph_index Type.pp_dump
        typ

let parse_table (type a) (module T : TABLE with type t = a) header ba =
  let open Result_ext.Let in
  let* entry =
    List.find_opt (fun entry -> Type.equals entry.Toc_entry.typ T.typ) header
    |> Option.to_result ~none:(`Table_not_found T.typ)
  in
  let sub = Byte_array.sub ba entry.offset entry.size in
  try Ok (T.parser (Byte_array.to_buf_read sub))
  with Failure msg -> Error (`Invalid_table (T.typ, msg))

let from_byte_array ba =
  let open Result_ext.Let in
  let* header =
    try Ok (Header.parser (Byte_array.to_buf_read ba))
    with Failure msg -> Error (`Invalid_header msg)
  in
  let* bitmap_table = parse_table (module Bitmap_table) header ba in
  let* encoding_table = parse_table (module Encoding_table) header ba in
  let* metric_table = parse_table (module Metric_table) header ba in
  let+ property_table = parse_table (module Property_table) header ba in
  { bitmap_table; encoding_table; metric_table; property_table }

let glyph_of_uchar t uc =
  let open Result_ext.Let in
  let code = Uchar.to_int uc in
  let glyph_index =
    match Encoding_table.lookup t.encoding_table code with
    | Ok i ->
        Logger.debug (fun m -> m "Using glyph index %d for character %d" i code);
        i
    | Error i ->
        Logger.warn (fun m ->
            m "Using default glyph index %d for character %d" i code);
        i
  in
  let* metric =
    Iarray_ext.get_opt t.metric_table.metrics glyph_index
    |> Option.to_result ~none:(`Not_found (Type.Metrics, glyph_index))
  in
  let+ bitmap = Bitmap_table.get t.bitmap_table metric glyph_index in
  Glyph.{ metric; bitmap }
