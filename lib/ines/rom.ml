open Std
module Logger = (val Logs.src_log @@ Logs.Src.create "Ines.Rom")

type error = [ `Invalid_constant of char array ]

module Consts = struct
  let ines_const : char iarray = [| 'N'; 'E'; 'S'; Char.chr 0x1A |]
  let ines_const_offset = 0
  let ines_const_len = 4
  let prg_rom_size_index = 4
  let chr_rom_size_index = 5
  let flags_6_index = 6
  let flags_7_index = 7
  let flags_8_index = 8
  let flags_9_index = 9
  let flags_10_index = 10

  module Flags_6 = struct
    let nametable_arrangement_bit = 0
    let has_prg_ram_bit = 1
    let has_trainer_bit = 2
    let has_alternative_nametable_layout_bit = 3
  end

  let prg_rom_offset = 16
  let prg_rom_size_shift = 14
  let chr_rom_size_shift = 13
end

module Nametable_arrangement = struct
  type t = Vertical | Horizontal

  let pp_dump =
    Fmt.using
      (function Vertical -> "Vertical" | Horizontal -> "Horizontal")
      Fmt.string
end

module Flags_6 = struct
  type t = {
    mapper_lower_nibble : int;
    has_alternative_nametable_layout : bool;
    has_trainer : bool;
    has_prg_ram : bool;
    nametable_arrangement : Nametable_arrangement.t;
  }

  let pp_dump =
    Fmt.Dump.(
      record
        [
          field "mapper_lower_nibble" (fun t -> t.mapper_lower_nibble) Fmt.int;
          field "has_alternative_nametable_layout"
            (fun t -> t.has_alternative_nametable_layout)
            Fmt.bool;
          field "has_trainer" (fun t -> t.has_trainer) Fmt.bool;
          field "has_prg_ram" (fun t -> t.has_trainer) Fmt.bool;
          field "nametable_arrangement"
            (fun t -> t.nametable_arrangement)
            Nametable_arrangement.pp_dump;
        ])

  let parse c =
    let i = Char.code c in

    {
      has_alternative_nametable_layout =
        Int_ext.bit_is_set i Consts.Flags_6.has_alternative_nametable_layout_bit;
      has_trainer = Int_ext.bit_is_set i Consts.Flags_6.has_trainer_bit;
      has_prg_ram = Int_ext.bit_is_set i Consts.Flags_6.has_prg_ram_bit;
      nametable_arrangement =
        (if Int_ext.bit_is_set i Consts.Flags_6.nametable_arrangement_bit then
           Horizontal
         else Vertical);
      mapper_lower_nibble = i lsr 4;
    }
end

type t = {
  prg_size : char;
  chr_size : char;
  flags_6 : Flags_6.t;
  prg_rom : Byte_array.t;
  chr_rom : Byte_array.t;
}

let pp_dump =
  Fmt.Dump.(
    record
      [
        field "prg_rom" (fun t -> t.prg_rom) Fmt_ext.opaque;
        field "chr_rom" (fun t -> t.chr_rom) Fmt_ext.opaque;
        field "prg_size" (fun t -> t.prg_size |> Char.code) Fmt.int;
        field "chr_size" (fun t -> t.chr_size |> Char.code) Fmt.int;
        field "flags_6" (fun t -> t.flags_6) Flags_6.pp_dump;
      ])

let make byte_array =
  let open Result_ext.Let in
  let const =
    Byte_array.(
      sub byte_array Consts.ines_const_offset Consts.ines_const_len |> to_array)
  in
  let* () =
    if not (Iarray_ext.equal_array ~equal:Char.equal Consts.ines_const const)
    then Error (`Invalid_constant const)
    else Ok ()
  in
  let prg_size = Byte_array.get byte_array Consts.prg_rom_size_index in
  let chr_size = Byte_array.get byte_array Consts.chr_rom_size_index in
  let flags_6 =
    Byte_array.get byte_array Consts.flags_6_index |> Flags_6.parse
  in
  let offset = Consts.prg_rom_offset in
  let prg_rom_size = Char.code prg_size lsl Consts.prg_rom_size_shift in
  let prg_rom = Byte_array.sub byte_array offset prg_rom_size in
  let offset = offset + prg_rom_size in
  let chr_rom_size = Char.code chr_size lsl Consts.chr_rom_size_shift in
  let chr_rom = Byte_array.sub byte_array offset chr_rom_size in
  let t = { prg_size; chr_size; flags_6; prg_rom; chr_rom } in
  Ok t
