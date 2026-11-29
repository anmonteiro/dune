open Stdune

type byte_order =
  | Big
  | Little

module Magic = struct
  type t =
    | Thin of byte_order * int
    | Fat of byte_order * int

  let decode = function
    | 0xfeedfacel -> Some (Thin (Big, 28))
    | 0xcefaedfel -> Some (Thin (Little, 28))
    | 0xfeedfacfl -> Some (Thin (Big, 32))
    | 0xcffaedfel -> Some (Thin (Little, 32))
    | 0xcafebabel -> Some (Fat (Big, 20))
    | 0xbebafecal -> Some (Fat (Little, 20))
    | 0xcafebabfl -> Some (Fat (Big, 32))
    | 0xbfbafecal -> Some (Fat (Little, 32))
    | _ -> None
  ;;
end

let int32 byte_order bytes pos =
  match byte_order with
  | Big -> Stdlib.String.get_int32_be bytes pos
  | Little -> Stdlib.String.get_int32_le bytes pos
;;

let uint32 byte_order bytes pos =
  Int64.logand (Int64.of_int32 (int32 byte_order bytes pos)) 0xffff_ffffL
;;

let int64 byte_order bytes pos =
  match byte_order with
  | Big -> Stdlib.String.get_int64_be bytes pos
  | Little -> Stdlib.String.get_int64_le bytes pos
;;

let requires_signature path =
  Io.with_file_in ~binary:true path ~f:(fun ic ->
    let length = Stdlib.LargeFile.in_channel_length ic in
    let invalid message =
      User_error.raise
        [ Pp.textf "Invalid Mach-O file %s: %s" (Path.to_string path) message ]
    in
    let check_range ~offset ~size =
      if
        Int64.compare offset 0L < 0
        || Int64.compare size 0L < 0
        || Int64.compare offset length > 0
        || Int64.compare size (Int64.sub length offset) > 0
      then invalid "truncated header or invalid offset"
    in
    let read offset size =
      check_range ~offset ~size:(Int64.of_int size);
      Stdlib.LargeFile.seek_in ic offset;
      match really_input_string ic size with
      | bytes -> bytes
      | exception End_of_file -> invalid "truncated header"
    in
    let thin offset byte_order header_size =
      let header = read offset header_size in
      (* sigtool's MachO::requiresSignature: MH_EXECUTE, MH_PRELOAD, MH_DYLIB,
         MH_DYLINKER, MH_BUNDLE and MH_KEXT_BUNDLE. *)
      match int32 byte_order header 12 with
      | 0x2l | 0x5l | 0x6l | 0x7l | 0x8l | 0xbl -> true
      | _ -> false
    in
    if Int64.compare length 4L < 0
    then false
    else (
      match Magic.decode (int32 Big (read 0L 4) 0) with
      | None -> false
      | Some (Thin (byte_order, header_size)) -> thin 0L byte_order header_size
      | Some (Fat (byte_order, arch_size)) ->
        let count = uint32 byte_order (read 0L 8) 4 in
        let arch_size64 = Int64.of_int arch_size in
        let table_size = Int64.mul count arch_size64 in
        check_range ~offset:8L ~size:table_size;
        if Int64.equal count 0L then invalid "empty architecture table";
        let rec loop remaining entry_offset =
          if Int64.equal remaining 0L
          then false
          else (
            let entry = read entry_offset arch_size in
            let offset =
              match arch_size with
              | 20 -> uint32 byte_order entry 8
              | _ -> int64 byte_order entry 8
            in
            let magic = read offset 4 in
            let requires_signature =
              match Magic.decode (int32 Big magic 0) with
              | Some (Thin (byte_order, header_size)) ->
                thin offset byte_order header_size
              | _ ->
                (* Universal static libraries contain archives, not Mach-O
                   headers, in their architecture slices. *)
                if String.equal magic "!<ar" && String.equal (read offset 8) "!<arch>\n"
                then false
                else invalid "invalid Mach-O slice"
            in
            requires_signature
            || loop (Int64.pred remaining) (Int64.add entry_offset arch_size64))
        in
        loop count 8L))
;;
