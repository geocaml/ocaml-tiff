(* Parses and interprets TIFF Image File Directory (IFD) metadata *)

type header = {
  kind : tiff_kind;
  byte_order : endianness;
  offset : Optint.Int63.t;
}

and tiff_kind = Tiff | Bigtiff
and endianness = Endian.endianness

let read_header ro =
  (* We may get more bytes than we want, but this is to support Bigtiffs *)
  let buf = Cstruct.create 16 in
  ro ~file_offset:Optint.Int63.zero [ buf ];
  let byte_order =
    match Cstruct.to_string ~off:0 ~len:2 buf with
    | "II" -> Endian.Little
    | "MM" -> Endian.Big
    | e ->
        Error.raisef Error.Malformed_file "Unknown endianness of TIFF file %s" e
  in
  let magic = Endian.uint16 ~offset:2 byte_order buf in
  let kind, offset =
    match magic with
    | 42 ->
        (Tiff, Endian.uint32 ~offset:4 byte_order buf |> Optint.Int63.of_int64)
    | 43 ->
        ( Bigtiff,
          Endian.uint64 ~offset:8 byte_order buf |> Optint.Int63.of_int64 )
    | i -> Error.raisef Error.Malformed_file "Unknown magic number: %d" i
  in
  { byte_order; kind; offset }

let write_header wo header =
  let buf = Cstruct.create 16 in

  Cstruct.blit_from_string
    (match header.byte_order with Endian.Little -> "II" | Endian.Big -> "MM")
    0 buf 0 2;

  (match header.kind with
  | Tiff ->
      Endian.set_uint16 ~offset:2 header.byte_order buf 42;
      Endian.set_uint32 ~offset:4 header.byte_order buf
        (header.offset |> Optint.Int63.to_int32)
  | Bigtiff ->
      Endian.set_uint16 ~offset:2 header.byte_order buf 43;
      (* Bytes 4-5 hold the offset size (always 8) and bytes 6-7 are
         reserved and must be zero; the buffer is zero-initialised. *)
      Endian.set_uint16 ~offset:4 header.byte_order buf 8;
      Endian.set_uint64 ~offset:8 header.byte_order buf
        (header.offset |> Optint.Int63.to_int64));

  wo ~file_offset:Optint.Int63.zero [ buf ]

let create_header ?(bigtiff = false) endian =
  let kind, offset =
    if bigtiff then (Bigtiff, Optint.Int63.of_int 16)
    else (Tiff, Optint.Int63.of_int 8)
  in
  let byte_order = endian in

  { byte_order; kind; offset }

type field =
  | Byte
  | Ascii
  | Short
  | Long
  | Rational
  | Sbyte
  | Undefined
  | Sshort
  | Slong
  | Srational
  | Float
  | Double
  | Ifd
  | Long8
  | Slong8
  | Ifd8

let field_of_int = function
  | 1 -> Byte
  | 2 -> Ascii
  | 3 -> Short
  | 4 -> Long
  | 5 -> Rational
  | 6 -> Sbyte
  | 7 -> Undefined
  | 8 -> Sshort
  | 9 -> Slong
  | 10 -> Srational
  | 11 -> Float
  | 12 -> Double
  | 13 -> Ifd
  | 16 -> Long8
  | 17 -> Slong8
  | 18 -> Ifd8
  | n -> Error.raisef Error.Malformed_file "Field kind %d" n

let field_to_int = function
  | Byte -> 1
  | Ascii -> 2
  | Short -> 3
  | Long -> 4
  | Rational -> 5
  | Sbyte -> 6
  | Undefined -> 7
  | Sshort -> 8
  | Slong -> 9
  | Srational -> 10
  | Float -> 11
  | Double -> 12
  | Ifd -> 13
  | Long8 -> 16
  | Slong8 -> 17
  | Ifd8 -> 18

let pp_field ppf = function
  | Byte -> Fmt.pf ppf "byte"
  | Ascii -> Fmt.pf ppf "ascii"
  | Short -> Fmt.pf ppf "short"
  | Long -> Fmt.pf ppf "long"
  | Rational -> Fmt.pf ppf "rational"
  | Sbyte -> Fmt.pf ppf "sbyte"
  | Undefined -> Fmt.pf ppf "undefined"
  | Sshort -> Fmt.pf ppf "sshort"
  | Slong -> Fmt.pf ppf "slong"
  | Srational -> Fmt.pf ppf "srational"
  | Float -> Fmt.pf ppf "float"
  | Double -> Fmt.pf ppf "double"
  | Ifd -> Fmt.pf ppf "ifd"
  | Long8 -> Fmt.pf ppf "long8"
  | Slong8 -> Fmt.pf ppf "slong8"
  | Ifd8 -> Fmt.pf ppf "ifd8"

let rec field_byte_size (x : field) =
  match x with
  | Byte -> 1
  | Ascii -> 1
  | Short -> 2
  | Long -> 4
  | Rational -> field_byte_size Long * 2
  | Sbyte -> 1
  | Undefined -> 1
  | Sshort -> 2
  | Slong -> 4
  | Srational -> field_byte_size Slong * 2
  | Float -> 4
  | Double -> 8
  | Ifd -> 4
  | Long8 -> 8
  | Slong8 -> 8
  | Ifd8 -> 8

type tag =
  | ImageWidth
  | ImageLength
  | BitsPerSample
  | Compression
  | PhotometricInterpretation
  | DocumentName
  | StripOffsets
  | RowsPerStrip
  | StripByteCounts
  | XResolution
  | YResolution
  | PlanarConfiguration
  | ResolutionUnit
  | SampleFormat
  | SamplesPerPixel
  | ModelPixelScale
  | ModelTiepoint
  | ModelTransformation
  | GeoDoubleParams
  | GeoAsciiParams
  | GeoKeyDirectory
  | Predictor
  | TileWidth
  | TileHeight
  | TileOffsets
  | TileByteCounts
  | GdalMetadata
  | NewSubfileType
  | FillOrder
  | ImageDescription
  | Orientation
  | PageNumber
  | Software
  | DateTime
  | ColorMap
  | ExtraSamples
  | Unknown of int

let tag_of_int = function
  | 256 -> ImageWidth
  | 257 -> ImageLength
  | 258 -> BitsPerSample
  | 259 -> Compression
  | 262 -> PhotometricInterpretation
  | 269 -> DocumentName
  | 273 -> StripOffsets
  | 277 -> SamplesPerPixel
  | 278 -> RowsPerStrip
  | 279 -> StripByteCounts
  | 282 -> XResolution
  | 283 -> YResolution
  | 284 -> PlanarConfiguration
  | 296 -> ResolutionUnit
  | 339 -> SampleFormat
  | 33550 -> ModelPixelScale
  | 33922 -> ModelTiepoint
  | 34264 -> ModelTransformation
  | 34736 -> GeoDoubleParams
  | 34737 -> GeoAsciiParams
  | 34735 -> GeoKeyDirectory
  | 317 -> Predictor
  | 322 -> TileWidth
  | 323 -> TileHeight
  | 324 -> TileOffsets
  | 325 -> TileByteCounts
  | 42112 -> GdalMetadata
  | 254 -> NewSubfileType
  | 266 -> FillOrder
  | 270 -> ImageDescription
  | 274 -> Orientation
  | 297 -> PageNumber
  | 305 -> Software
  | 306 -> DateTime
  | 320 -> ColorMap
  | 338 -> ExtraSamples
  | i -> Unknown i

let tag_to_int = function
  | ImageWidth -> 256
  | ImageLength -> 257
  | BitsPerSample -> 258
  | Compression -> 259
  | PhotometricInterpretation -> 262
  | DocumentName -> 269
  | StripOffsets -> 273
  | SamplesPerPixel -> 277
  | RowsPerStrip -> 278
  | StripByteCounts -> 279
  | XResolution -> 282
  | YResolution -> 283
  | PlanarConfiguration -> 284
  | ResolutionUnit -> 296
  | SampleFormat -> 339
  | ModelPixelScale -> 33550
  | ModelTiepoint -> 33922
  | ModelTransformation -> 34264
  | GeoDoubleParams -> 34736
  | GeoAsciiParams -> 34737
  | GeoKeyDirectory -> 34735
  | Predictor -> 317
  | TileWidth -> 322
  | TileHeight -> 323
  | TileOffsets -> 324
  | TileByteCounts -> 325
  | GdalMetadata -> 42112
  | NewSubfileType -> 254
  | FillOrder -> 266
  | ImageDescription -> 270
  | Orientation -> 274
  | PageNumber -> 297
  | Software -> 305
  | DateTime -> 306
  | ColorMap -> 320
  | ExtraSamples -> 338
  | Unknown i -> i

let tag_to_fields = function
  | ImageLength | ImageWidth | RowsPerStrip | StripOffsets | StripByteCounts
  | TileWidth | TileByteCounts | TileHeight | Unknown _ ->
      [ Short; Long ]
  | BitsPerSample | Compression | PhotometricInterpretation | SamplesPerPixel
  | ResolutionUnit | PlanarConfiguration | SampleFormat | Predictor
  | GeoKeyDirectory | FillOrder | Orientation | PageNumber | ColorMap
  | ExtraSamples ->
      [ Short ]
  | TileOffsets | NewSubfileType -> [ Long ]
  | ModelPixelScale | ModelTiepoint | ModelTransformation | GeoDoubleParams ->
      [ Double ]
  | GeoAsciiParams | GdalMetadata | DocumentName | ImageDescription | Software
  | DateTime ->
      [ Ascii ]
  | XResolution | YResolution -> [ Rational ]

let pp_tag ppf (x : tag) =
  match x with
  | ImageWidth -> Fmt.string ppf "image-width"
  | ImageLength -> Fmt.string ppf "image-length"
  | BitsPerSample -> Fmt.string ppf "bits-per-sample"
  | Compression -> Fmt.string ppf "compression"
  | PhotometricInterpretation -> Fmt.string ppf "photometric-interpretation"
  | DocumentName -> Fmt.string ppf "document-name"
  | StripOffsets -> Fmt.string ppf "strip-offsets"
  | RowsPerStrip -> Fmt.string ppf "rows-per-strip"
  | StripByteCounts -> Fmt.string ppf "strip-byte-counts"
  | XResolution -> Fmt.string ppf "x-resolution"
  | YResolution -> Fmt.string ppf "y-resolution"
  | ResolutionUnit -> Fmt.string ppf "resolution-unit"
  | PlanarConfiguration -> Fmt.string ppf "planar-configuration"
  | SampleFormat -> Fmt.string ppf "sample-format"
  | SamplesPerPixel -> Fmt.string ppf "samples-per-pixel"
  | ModelPixelScale -> Fmt.string ppf "model-pixel-scale"
  | ModelTiepoint -> Fmt.string ppf "model-tiepoint"
  | ModelTransformation -> Fmt.string ppf "model-transformation"
  | GeoDoubleParams -> Fmt.string ppf "geo-double-params"
  | GeoAsciiParams -> Fmt.string ppf "geo-ascii-params"
  | GeoKeyDirectory -> Fmt.string ppf "geo-key-directory"
  | Predictor -> Fmt.string ppf "predictor"
  | TileWidth -> Fmt.string ppf "tile-width"
  | TileHeight -> Fmt.string ppf "tile-height"
  | TileOffsets -> Fmt.string ppf "tile-offsets"
  | TileByteCounts -> Fmt.string ppf "tile-byte-counts"
  | GdalMetadata -> Fmt.string ppf "gdal-metadata"
  | NewSubfileType -> Fmt.string ppf "new-subfile-type"
  | FillOrder -> Fmt.string ppf "fill-order"
  | ImageDescription -> Fmt.string ppf "image-description"
  | Orientation -> Fmt.string ppf "orientation"
  | PageNumber -> Fmt.string ppf "page-number"
  | Software -> Fmt.string ppf "software"
  | DateTime -> Fmt.string ppf "date-time"
  | ColorMap -> Fmt.string ppf "color-map"
  | ExtraSamples -> Fmt.string ppf "extra-samples"
  | Unknown i -> Fmt.pf ppf "unknown-%i" i

type offset =
  | Immediate of int64
  | Offset of int64
  | Read of Optint.Int63.t * Cstruct.t list
      (** Offsets come in three different kinds, either an immediate value if it
          fits in the size of the offset (4 or 8 bytes). An offset into a file
          that still needs to be read or a cached read from that offset. *)

type entry = {
  tag : tag;
  field : field;
  count : int64;
  mutable offset : offset;
}

type t = {
  entries : entry list;
  data_offsets : int list;
  data_bytecounts : int list;
  header : header;
  ro : File.ro;
  next_ifd : Optint.Int63.t;
}

type entry_values =
  | Ints of int list
  | String of string
  | Doubles of float list
  | Rationals of (int * int) list

type compression =
  | No_compression
  | CCITTRLE
  | PACKBITS
  | CCITTFAX3
  | CCITTFAX4
  | LZW
  | OJPEG
  | JPEG
  | DEFLATE
  | ADOBE_DEFLATE
  | Other of int

let compression_to_string = function
  | No_compression -> "No_compression"
  | CCITTRLE -> "CCITTRLE"
  | PACKBITS -> "PACKBITS"
  | CCITTFAX3 -> "CCITTFAX3"
  | CCITTFAX4 -> "CCITTFAX4"
  | LZW -> "LZW"
  | OJPEG -> "OJPEG"
  | JPEG -> "JPEG"
  | DEFLATE -> "DEFLATE"
  | ADOBE_DEFLATE -> "ADOBE_DEFLATE"
  | Other i -> "Other " ^ string_of_int i

let compression_of_int = function
  | 1 -> No_compression
  | 2 -> CCITTRLE
  | 32773 -> PACKBITS
  | 3 -> CCITTFAX3
  | 4 -> CCITTFAX4
  | 5 -> LZW
  | 6 -> OJPEG
  | 7 -> JPEG
  | 32946 -> DEFLATE
  | 8 -> ADOBE_DEFLATE
  | i -> Other i

let compression_to_int = function
  | No_compression -> 1
  | CCITTRLE -> 2
  | PACKBITS -> 32773
  | CCITTFAX3 -> 3
  | CCITTFAX4 -> 4
  | LZW -> 5
  | OJPEG -> 6
  | JPEG -> 7
  | DEFLATE -> 32946
  | ADOBE_DEFLATE -> 8
  | Other i -> i

type predictor = No_predictor | HorizontalDifferencing | Unknown of int

let predictor_of_int = function
  | 1 -> No_predictor
  | 2 -> HorizontalDifferencing
  | i -> Unknown i

let predictor_to_int = function
  | No_predictor -> 1
  | HorizontalDifferencing -> 2
  | Unknown i -> i

type sample_format =
  | UnsignedInteger
  | SignedInteger
  | IEEEFloatingPoint
  | Undefined
  | Unknown of int

let pp_sample_format ppf = function
  | UnsignedInteger -> Fmt.string ppf "Unsigned Integer"
  | SignedInteger -> Fmt.string ppf "Signed Integer"
  | IEEEFloatingPoint -> Fmt.string ppf "IEEEFloatingPoint"
  | Undefined -> Fmt.string ppf "Undefined"
  | Unknown n -> Fmt.pf ppf "Unknown %i" n

let sample_format_of_int = function
  | 1 -> UnsignedInteger
  | 2 -> SignedInteger
  | 3 -> IEEEFloatingPoint
  | 4 -> Undefined
  | i -> Unknown i

let sample_format_to_int = function
  | UnsignedInteger -> 1
  | SignedInteger -> 2
  | IEEEFloatingPoint -> 3
  | Undefined -> 4
  | Unknown i -> i

type planar_configuration = Chunky | Planar | Unknown of int

let planar_configuration_of_int = function
  | 1 -> Chunky
  | 2 -> Planar
  | i -> Unknown i

let planar_configuration_to_int = function
  | Chunky -> 1
  | Planar -> 2
  | Unknown i -> i

type photometric_interpretation =
  | WhiteIsZero
  | BlackIsZero
  | RGB
  | RGBPalette
  | TransparencyMask
  | CMYK
  | YCbCr
  | CIELab
  | Unknown of int

let photometric_interpretation_of_int = function
  | 0 -> WhiteIsZero
  | 1 -> BlackIsZero
  | 2 -> RGB
  | 3 -> RGBPalette
  | 4 -> TransparencyMask
  | 5 -> CMYK
  | 6 -> YCbCr
  | 7 -> CIELab
  | i -> Unknown i

let photometric_interpretation_to_int = function
  | WhiteIsZero -> 0
  | BlackIsZero -> 1
  | RGB -> 2
  | RGBPalette -> 3
  | TransparencyMask -> 4
  | CMYK -> 5
  | YCbCr -> 6
  | CIELab -> 7
  | Unknown i -> i

let entries t = t.entries
let data_offsets t = t.data_offsets
let data_bytecounts t = t.data_bytecounts

let pp_offset ppf = function
  | Immediate i -> Fmt.pf ppf "imm(%Ld)" i
  | Offset o -> Fmt.pf ppf "off(%Ld)" o
  | Read (o, bufs) ->
      Fmt.pf ppf "cached(%i bufs %@ %a)" (List.length bufs) Optint.Int63.pp o

let pp_entry ppf e =
  Fmt.pf ppf "tag: %a, field: %a, count: %Ld, offset: %a" pp_tag e.tag pp_field
    e.field e.count pp_offset e.offset

let lookup e tag = List.find_opt (fun e -> e.tag = tag) e
let lookup_exn e tag = List.find (fun e -> e.tag = tag) e

let get_immediate e =
  match e.offset with
  | Immediate i -> i
  | off ->
      Error.raisef Error.Invalid_argument
        "Tried to coerce a non-immediate value (%a)." pp_offset off

let read_entry e =
  match e.field with
  | Short -> get_immediate e |> Int64.to_int
  | Long -> get_immediate e |> Int64.to_int
  | Long8 -> get_immediate e |> Int64.to_int
  | _ ->
      Error.raisef Error.Malformed_file "Bad entry for short read: %a" pp_entry
        e

let height e = lookup_exn e.entries ImageLength |> read_entry
let width e = lookup_exn e.entries ImageWidth |> read_entry

let rows_per_strip e =
  match lookup e.entries RowsPerStrip with
  | None -> height e
  | Some entry -> read_entry entry

let samples_per_pixel e =
  try lookup_exn e.entries SamplesPerPixel |> read_entry with Not_found -> 1

let add_int optint i = Optint.Int63.(add optint (of_int i))

let is_immediate_raw ~count field =
  let size = Int64.of_int (field_byte_size field) in
  count >= 0L && count <= Int64.div 4L size

let is_immediate_raw_big ~count field =
  let size = Int64.of_int (field_byte_size field) in
  count >= 0L && count <= Int64.div 8L size

let get_dataset_offsets endian entries reader =
  let read_strips ~strip_count ~strip_bytes ~strip_offsets buf =
    let strips = ref [] in
    let get_offset ~offset buf = function
      | Short -> Endian.uint16 ~offset endian buf
      | Long -> Endian.uint32 ~offset endian buf |> Int64.to_int
      | Long8 -> Endian.uint64 ~offset endian buf |> Int64.to_int
      | _ ->
          Error.raise_error Error.Unsupported_feature
            "Unsupported strip offset field type"
    in
    for i = 0 to strip_count - 1 do
      strips :=
        get_offset ~offset:(i * strip_bytes) buf strip_offsets.field :: !strips
    done;
    List.rev !strips
  in
  match lookup entries StripOffsets with
  | None -> []
  | Some strip_offsets -> (
      let strip_count = Int64.to_int strip_offsets.count in
      let strip_bytes =
        match strip_offsets.field with
        | Short -> 2
        | Long -> 4
        | Long8 -> 8
        | _ ->
            Error.raisef Error.Unsupported_feature
              "Unsupported strip length: %a" pp_field strip_offsets.field
      in
      match strip_offsets.offset with
      | Immediate _ -> [ read_entry strip_offsets ]
      | Offset offset ->
          let length = strip_count * strip_bytes in
          let buf = Cstruct.create length in
          let strip_offset = Optint.Int63.of_int64 offset in
          reader ~file_offset:strip_offset [ buf ];
          read_strips ~strip_count ~strip_bytes ~strip_offsets buf
      | Read (_o, [ buf ]) ->
          read_strips ~strip_count ~strip_bytes ~strip_offsets buf
      | Read _ ->
          Error.raise_error Error.Internal_error
            "Reading data offsets: impossible number of strip buffers")

let get_bytecounts endian entries reader =
  let read_bytecounts ~strip_bytes ~strip_count ~strip_offsets buf =
    let strips = ref [] in
    let get_offset ~offset buf = function
      | Short -> Endian.uint16 ~offset endian buf
      | Long -> Endian.uint32 ~offset endian buf |> Int64.to_int
      | Long8 -> Endian.uint64 ~offset endian buf |> Int64.to_int
      | _ ->
          Error.raisef Error.Unsupported_feature "Unsupported strip length: %a"
            pp_field strip_offsets.field
    in
    for i = 0 to strip_count - 1 do
      strips :=
        get_offset ~offset:(i * strip_bytes) buf strip_offsets.field :: !strips
    done;
    List.rev !strips
  in
  match lookup entries StripByteCounts with
  | None -> []
  | Some strip_offsets -> (
      let strip_count = Int64.to_int strip_offsets.count in
      let strip_bytes =
        match strip_offsets.field with
        | Short -> 2
        | Long -> 4
        | Long8 -> 8
        | _ ->
            Error.raisef Error.Unsupported_feature
              "Unsupported strip length: %a" pp_field strip_offsets.field
      in
      match strip_offsets.offset with
      | Immediate _ -> [ read_entry strip_offsets ]
      | Offset offset ->
          let length = strip_count * strip_bytes in
          let buf = Cstruct.create length in
          let strip_offset = Optint.Int63.of_int64 offset in
          reader ~file_offset:strip_offset [ buf ];
          read_bytecounts ~strip_bytes ~strip_offsets ~strip_count buf
      | Read (_o, [ buf ]) ->
          read_bytecounts ~strip_bytes ~strip_offsets ~strip_count buf
      | Read _ ->
          Error.raise_error Error.Internal_error
            "Reading data offsets: impossible number of strip buffers")

let max_group lst n =
  let rec loop acc t =
    match (acc, t) with
    | [], _ -> assert false
    | _, [] -> List.rev acc
    | a :: acc, v :: vs ->
        if List.length a >= n then loop ([ v ] :: List.rev a :: acc) vs
        else loop ((v :: a) :: acc) vs
  in
  loop [ [] ] lst

let read_entry_raw' offset field count reader =
  match offset with
  | Immediate _ -> assert false
  | Read (off, bufs) -> (off, bufs)
  | Offset offset ->
      let file_offset = offset |> Optint.Int63.of_int64 in
      let byte_size = field_byte_size field in
      let bufs = List.init count (fun _ -> Cstruct.create byte_size) in
      let groups = if count > 256 then max_group bufs 256 else [ bufs ] in
      let run () =
        (* TODO: Common Fiber.List.map abstraction ? *)
        List.fold_left
          (fun file_offset bufs ->
            reader ~file_offset bufs;
            Optint.Int63.add file_offset
              (Optint.Int63.of_int
                 (List.fold_left
                    (fun acc buf -> Cstruct.length buf + acc)
                    0 bufs)))
          file_offset groups
      in
      let (_ : Optint.Int63.t) = run () in
      (file_offset, List.concat groups)

let read_entry_raw ?count entry r =
  let count =
    match count with Some c -> c | None -> entry.count |> Int64.to_int
  in
  let off, bufs = read_entry_raw' entry.offset entry.field count r in
  entry.offset <- Read (off, bufs);
  bufs

let pixel_scale t =
  let entry = lookup_exn t.entries ModelPixelScale in
  let scales = read_entry_raw entry t.ro in
  if List.length scales <> 3 then
    Error.raise_error Malformed_file "expected three values for the pixel scale";
  List.map (Endian.double t.header.byte_order) scales |> Array.of_list

let document_name t =
  let entry = lookup_exn t.entries DocumentName in
  let s = Cstruct.concat (read_entry_raw entry t.ro) |> Cstruct.to_string in
  String.sub s 0 (String.length s - 1)

let bits_per_sample t =
  match lookup t.entries BitsPerSample with
  | None -> [ 1 ]
  | Some entry -> (
      match entry.offset with
      | Immediate imm when entry.count = 1L ->
          [ Int64.to_int (Int64.logand imm 0xFFFFL) ]
      | Immediate imm ->
          let count = Int64.to_int entry.count in
          let slot_size = match t.header.kind with Tiff -> 4 | Bigtiff -> 8 in
          let buf = Cstruct.create 8 in
          Cstruct.BE.set_uint64 buf 0 imm;
          let start = 8 - slot_size in
          let short_offset i =
            match t.header.byte_order with
            | Endian.Big -> start + (2 * i)
            | Endian.Little -> 8 - (2 * (i + 1))
          in
          if count < 0 || count > slot_size / 2 then
            Error.raise_error Error.Malformed_file
              "Invalid inline BitsPerSample count";
          List.init count (fun i -> Cstruct.BE.get_uint16 buf (short_offset i))
      | _ ->
          let scales = read_entry_raw entry t.ro in
          List.map (Endian.uint16 t.header.byte_order) scales)

let planar_configuration t =
  try
    lookup_exn t.entries PlanarConfiguration
    |> read_entry |> planar_configuration_of_int
  with Not_found -> Chunky

let color_map t =
  match lookup t.entries ColorMap with
  | None -> None
  | Some entry ->
      let values =
        read_entry_raw entry t.ro
        |> List.map (Endian.uint16 t.header.byte_order)
        |> Array.of_list
      in
      let len = Array.length values in
      if len mod 3 <> 0 then
        Error.raise_error Error.Malformed_file
          "ColorMap count is not a multiple of 3";
      let n = len / 3 in
      Some
        (Array.init n (fun i ->
             (values.(i), values.(n + i), values.((2 * n) + i))))

let compression t =
  match lookup t.entries Compression with
  | None -> No_compression
  | Some entry -> read_entry entry |> compression_of_int

let tiepoint t =
  let entry = lookup_exn t.entries ModelTiepoint in
  let scales = read_entry_raw entry t.ro in
  if List.length scales mod 6 <> 0 then
    Error.raise_error Malformed_file
      "expected the number of tiepoints to be divisible by six";
  List.map (Endian.double t.header.byte_order) scales |> Array.of_list

let transformation t =
  let entry = lookup_exn t.entries ModelTransformation in
  let scales = read_entry_raw entry t.ro in
  if List.length scales <> 16 then
    Error.raise_error Malformed_file "expected sixteen transformation scales";
  List.map (Endian.double t.header.byte_order) scales |> Array.of_list

let geo_double_params t =
  let entry = lookup_exn t.entries GeoDoubleParams in
  let doubles = read_entry_raw entry t.ro in
  Array.map (Endian.double t.header.byte_order) (Array.of_list doubles)

let string_of_int64 endianness i =
  let buf = Cstruct.create 8 in
  if endianness = Endian.Big then Cstruct.BE.set_uint64 buf 0 i;
  if endianness = Endian.Little then Cstruct.LE.set_uint64 buf 0 i;
  Cstruct.to_string buf

let geo_ascii_params_raw t =
  let entry = lookup_exn t.entries GeoAsciiParams in
  match entry.offset with
  | Immediate imm -> string_of_int64 t.header.byte_order imm
  | Offset _ | Read _ ->
      let ascii = read_entry_raw entry t.ro in
      Cstruct.concat ascii |> Cstruct.to_string

let geo_ascii_params t =
  (* https://docs.ogc.org/is/19-008r4/19-008r4.html#_requirements_class_geoasciiparamstag *)
  let s = geo_ascii_params_raw t in
  let len = String.length s in
  (* Remove the ASCII null byte *)
  let s = String.sub s 0 (len - 1) in
  String.split_on_char '|' s |> List.filter (fun v -> not (String.equal "" v))

module GeoKeys = struct
  type ifd = t

  type key =
    | GTModelTypeGeoKey
    | GTRasterTypeGeoKey
    | GTCitationGeoKey
    | GeographicTypeGeoKey
    | GeogCitationGeoKey
    | GeogGeodeticDatumGeoKey
    | GeogLinearUnitsGeoKey
    | GeogAngularUnitsGeoKey
    | GeogEllipsoidGeoKey
    | GeogSemiMajorAxisGeoKey
    | GeogInvFlatteningGeoKey
    | GeogTOWGS84GeoKey
    | ProjectedCRS
    | PCSCitationGeoKey
    | ProjectionGeoKey
    | ProjCoordTransGeoKey
    | ProjLinearUnitsGeoKey
    | ProjStdParallel1GeoKey
    | ProjStdParallel2GeoKey
    | ProjNatOriginLongGeoKey
    | ProjNatOriginLatGeoKey
    | ProjFalseEastingGeoKey
    | ProjFalseNorthingGeoKey
    | ProjCenterLongGeoKey
    | ProjCenterLatGeoKey
    | ProjScaleAtNatOriginGeoKey
    | Unknown of int

  let pp_key ppf = function
    | Unknown i -> Fmt.pf ppf "unknown-%i" i
    | GTModelTypeGeoKey -> Fmt.string ppf "gt-model-type"
    | GTRasterTypeGeoKey -> Fmt.string ppf "gt-raster-type"
    | GeographicTypeGeoKey -> Fmt.string ppf "geographic-type"
    | GeogCitationGeoKey -> Fmt.string ppf "geog-citation"
    | GeogAngularUnitsGeoKey -> Fmt.string ppf "geog-angular-units"
    | GeogSemiMajorAxisGeoKey -> Fmt.string ppf "geog-semi-major-axis"
    | GeogInvFlatteningGeoKey -> Fmt.string ppf "geog-inv-flattening"
    | ProjectedCRS -> Fmt.string ppf "projected-crs"
    | GTCitationGeoKey -> Fmt.string ppf "gt-citation"
    | GeogGeodeticDatumGeoKey -> Fmt.string ppf "geog-geodetic-datum"
    | GeogLinearUnitsGeoKey -> Fmt.string ppf "geog-linear-units"
    | GeogEllipsoidGeoKey -> Fmt.string ppf "geog-ellipsoid"
    | GeogTOWGS84GeoKey -> Fmt.string ppf "geog-to-wgs84"
    | PCSCitationGeoKey -> Fmt.string ppf "pcs-citation"
    | ProjectionGeoKey -> Fmt.string ppf "projection"
    | ProjCoordTransGeoKey -> Fmt.string ppf "proj-coord-trans"
    | ProjLinearUnitsGeoKey -> Fmt.string ppf "proj-linear-units"
    | ProjStdParallel1GeoKey -> Fmt.string ppf "proj-std-parallel-1"
    | ProjStdParallel2GeoKey -> Fmt.string ppf "proj-std-parallel-2"
    | ProjNatOriginLongGeoKey -> Fmt.string ppf "proj-nat-origin-long"
    | ProjNatOriginLatGeoKey -> Fmt.string ppf "proj-nat-origin-lat"
    | ProjFalseEastingGeoKey -> Fmt.string ppf "proj-false-easting"
    | ProjFalseNorthingGeoKey -> Fmt.string ppf "proj-false-northing"
    | ProjCenterLongGeoKey -> Fmt.string ppf "proj-center-long"
    | ProjCenterLatGeoKey -> Fmt.string ppf "proj-center-lat"
    | ProjScaleAtNatOriginGeoKey -> Fmt.string ppf "proj-scale-at-nat-origin"

  let key_of_id = function
    | 1024 -> GTModelTypeGeoKey
    | 1025 -> GTRasterTypeGeoKey
    | 2048 -> GeographicTypeGeoKey
    | 2049 -> GeogCitationGeoKey
    | 2054 -> GeogAngularUnitsGeoKey
    | 2057 -> GeogSemiMajorAxisGeoKey
    | 2059 -> GeogInvFlatteningGeoKey
    | 3072 -> ProjectedCRS
    | 1026 -> GTCitationGeoKey
    | 2050 -> GeogGeodeticDatumGeoKey
    | 2052 -> GeogLinearUnitsGeoKey
    | 2056 -> GeogEllipsoidGeoKey
    | 2062 -> GeogTOWGS84GeoKey
    | 3073 -> PCSCitationGeoKey
    | 3074 -> ProjectionGeoKey
    | 3075 -> ProjCoordTransGeoKey
    | 3076 -> ProjLinearUnitsGeoKey
    | 3078 -> ProjStdParallel1GeoKey
    | 3079 -> ProjStdParallel2GeoKey
    | 3080 -> ProjNatOriginLongGeoKey
    | 3081 -> ProjNatOriginLatGeoKey
    | 3082 -> ProjFalseEastingGeoKey
    | 3083 -> ProjFalseNorthingGeoKey
    | 3088 -> ProjCenterLongGeoKey
    | 3089 -> ProjCenterLatGeoKey
    | 3092 -> ProjScaleAtNatOriginGeoKey
    | i -> Unknown i

  type model_type = Projected | Geographic | Geocentric | Other of int

  let model_type_of_int = function
    | 1 -> Projected
    | 2 -> Geographic
    | 3 -> Geocentric
    | i -> Other i

  type raster_type = RasterPixelIsArea | RasterPixelIsPoint | Other of int

  let raster_type_of_int = function
    | 1 -> RasterPixelIsArea
    | 2 -> RasterPixelIsPoint
    | i -> Other i

  type angular_units =
    | Radian
    | Degree
    | Arc_minute
    | Arc_second
    | Grad
    | Gon
    | DMS
    | DMS_hemisphere

  let angular_units_of_int = function
    | 9101 -> Radian
    | 9102 -> Degree
    | 9103 -> Arc_minute
    | 9104 -> Arc_second
    | 9105 -> Grad
    | 9106 -> Gon
    | 9107 -> DMS
    | 9108 -> DMS_hemisphere
    | i -> Error.raisef Error.Unsupported_feature "Unknown angular units: %d" i

  let angular_units_to_string = function
    | Radian -> "radian"
    | Degree -> "degree"
    | Arc_minute -> "arc-minute"
    | Arc_second -> "arc-second"
    | Grad -> "grad"
    | Gon -> "gon"
    | DMS -> "dms"
    | DMS_hemisphere -> "dms-hemisphere"

  type entry = {
    key : key;
    field : [ `Immediate | `Loc of int ];
    count : int;
    offset : int64; (* Overallocate for normal tiffs but needed for bigtiffs *)
  }

  let pp_field ppf = function
    | `Immediate -> Fmt.pf ppf "imm"
    | `Loc i -> pp_tag ppf (tag_of_int i)

  let pp_entry ppf e =
    Fmt.pf ppf "geokey: %a, field: %a, count: %i, value/offset: %Ld" pp_key
      e.key pp_field e.field e.count e.offset

  type t = {
    version : int;
    revision : int;
    minor : int;
    geo_entries : entry list;
  }

  let entries t =
    let entry = lookup_exn t.entries GeoKeyDirectory in
    let ascii = read_entry_raw entry t.ro in
    let values = List.map (Endian.uint16 t.header.byte_order) ascii in
    match values with
    | version :: revision :: minor :: _count :: rest ->
        let rec loop acc = function
          | key :: field :: count :: voff :: more ->
              let k = key_of_id key in
              let f = if field = 0 then `Immediate else `Loc field in
              let e =
                { key = k; field = f; count; offset = Int64.of_int voff }
              in
              loop (e :: acc) more
          | _ -> List.rev acc
        in
        let geo_entries = loop [] rest in
        { version; revision; minor; geo_entries }
    | _ -> Error.raise_error Error.Malformed_file "GeoKeyDirectory Malformed!"

  let get_geo_entries t = t.geo_entries

  let pp ppf t =
    Fmt.pf ppf "version: %i, revision: %i, minor: %i, count: %i\n" t.version
      t.revision t.minor
      (List.length t.geo_entries);
    Fmt.(list ~sep:Fmt.cut pp_entry) ppf t.geo_entries

  let lookup_key_exn e key = List.find (fun e -> e.key = key) e

  let model_type e =
    let key = lookup_key_exn e.geo_entries GTModelTypeGeoKey in
    key.offset |> Int64.to_int |> model_type_of_int

  let angular_units e =
    let key = lookup_key_exn e.geo_entries GeogAngularUnitsGeoKey in
    key.offset |> Int64.to_int |> angular_units_of_int

  let raster_type e =
    let key = lookup_key_exn e.geo_entries GTRasterTypeGeoKey in
    key.offset |> Int64.to_int |> raster_type_of_int

  let projected_crs e =
    let entry = lookup_key_exn e.geo_entries ProjectedCRS in
    Int64.to_int entry.offset

  let geo_citation t e =
    let key = lookup_key_exn e.geo_entries GeogCitationGeoKey in
    match key.field with
    | `Immediate -> assert false
    | `Loc i -> (
        match tag_of_int i with
        | GeoAsciiParams ->
            let s = geo_ascii_params_raw t in
            String.sub s (Int64.to_int key.offset) (key.count - 1)
        | _ -> "Unknown")

  let semi_major_axis t e =
    let key = lookup_key_exn e.geo_entries GeogSemiMajorAxisGeoKey in
    match key.field with
    | `Immediate -> assert false
    | `Loc i -> (
        match tag_of_int i with
        | GeoDoubleParams -> (geo_double_params t).(Int64.to_int key.offset)
        | _ ->
            Error.raise_error Error.Malformed_file
              "Unknown location of semi major axis double")

  let inv_flattening t e =
    let key = lookup_key_exn e.geo_entries GeogInvFlatteningGeoKey in
    match key.field with
    | `Immediate -> assert false
    | `Loc i -> (
        match tag_of_int i with
        | GeoDoubleParams -> (geo_double_params t).(Int64.to_int key.offset)
        | _ ->
            Error.raise_error Error.Malformed_file
              "Unknown location of semi major axis double")
end

let geo_key_directory t = GeoKeys.entries t

let predictor t =
  try
    let entry = lookup_exn t.entries Predictor in
    Int64.to_int (get_immediate entry) |> predictor_of_int
  with Not_found -> No_predictor

let sample_format t =
  try
    let entry = lookup_exn t.entries SampleFormat in
    if entry.field <> Short then
      Fmt.invalid_arg "SampleFormat entry must use SHORT values";
    (* SampleFormat has one SHORT per sample. A single value fits in the
       entry itself, but e.g. an RGB image has three, so they are stored
       elsewhere in the file and the entry holds their offset. For BigTIFF,
       up to four values are inline but only the first is kept by the parser.
       A zero-count entry falls back to the TIFF default. *)
    let values =
      match entry.offset with
      | Immediate value -> [ Int64.to_int value ]
      | _ ->
          read_entry_raw entry t.ro
          |> List.map (Endian.uint16 t.header.byte_order)
    in
    match values with
    | [] -> [ UnsignedInteger ]
    | _ -> List.map sample_format_of_int values
  with Not_found -> [ UnsignedInteger ]

let tile_width t =
  let entry = lookup_exn t.entries TileWidth in
  Int64.to_int (get_immediate entry)

let tile_height t =
  let entry = lookup_exn t.entries TileHeight in
  Int64.to_int (get_immediate entry)

let tiles_across t =
  let twidth = tile_width t in
  (width t + twidth - 1) / twidth

let tiles_down t =
  let theight = tile_height t in
  (height t + theight - 1) / theight

let tile_offsets t =
  let entry = lookup_exn t.entries TileOffsets in
  let offsets = read_entry_raw entry t.ro in
  List.map (Endian.uint64 t.header.byte_order) offsets

let tile_byte_counts t =
  let entry = lookup_exn t.entries TileByteCounts in
  let offsets = read_entry_raw entry t.ro in
  if field_byte_size entry.field = 4 then
    List.map (Endian.uint32 t.header.byte_order) offsets
  else List.map (Endian.uint64 t.header.byte_order) offsets

let v ~file_offset header reader =
  let endian = header.byte_order in
  let incr_offset = add_int file_offset in
  (* More than Tiff needs, but how much Bigtiff needs *)
  let size_buf = Cstruct.create 8 in
  let bufs = [ size_buf ] in
  reader ~file_offset bufs;
  let read, count =
    match header.kind with
    | Tiff -> (2, Endian.uint16 endian size_buf)
    | Bigtiff -> (8, Endian.uint64 endian size_buf |> Int64.to_int)
  in
  let entry_size = if header.kind = Tiff then 12 else 20 in
  let buf = Cstruct.create (entry_size * count) in
  let next_ifd_buf =
    Cstruct.create (match header.kind with Tiff -> 4 | Bigtiff -> 8)
  in
  reader ~file_offset:(incr_offset read) [ buf; next_ifd_buf ];
  let _read = Read (file_offset, [ buf ]) in
  let entries = ref [] in
  for i = 0 to count - 1 do
    match header.kind with
    | Tiff ->
        let base_offset = i * entry_size in
        let tag = Endian.uint16 ~offset:base_offset endian buf |> tag_of_int in
        let field =
          Endian.uint16 ~offset:(base_offset + 2) endian buf |> field_of_int
        in
        let count = Endian.uint32 ~offset:(base_offset + 4) endian buf in
        let is_immediate = is_immediate_raw ~count field in
        let offset =
          match (is_immediate, field) with
          | true, Byte ->
              Cstruct.get_uint8 buf (base_offset + 8) |> Int64.of_int
          | true, Short when count = 1L ->
              Endian.uint16 ~offset:(base_offset + 8) endian buf |> Int64.of_int
          | true, Short -> Endian.uint32 ~offset:(base_offset + 8) endian buf
          | _ -> Endian.uint32 ~offset:(base_offset + 8) endian buf
        in
        let offset = if is_immediate then Immediate offset else Offset offset in
        let entry = { tag; field; count; offset } in
        entries := entry :: !entries
    | Bigtiff ->
        let base_offset = i * entry_size in
        let tag = Endian.uint16 ~offset:base_offset endian buf |> tag_of_int in
        let field =
          Endian.uint16 ~offset:(base_offset + 2) endian buf |> field_of_int
        in
        let count = Endian.uint64 ~offset:(base_offset + 4) endian buf in
        let is_immediate = is_immediate_raw_big ~count field in
        let offset =
          match (is_immediate, field) with
          | true, Byte ->
              Cstruct.get_uint8 buf (base_offset + 12) |> Int64.of_int
          | true, Short when count = 1L ->
              Endian.uint16 ~offset:(base_offset + 12) endian buf
              |> Int64.of_int
          | true, Short -> Endian.uint64 ~offset:(base_offset + 12) endian buf
          | true, Long -> Endian.uint32 ~offset:(base_offset + 12) endian buf
          | _ -> Endian.uint64 ~offset:(base_offset + 12) endian buf
        in
        let offset = if is_immediate then Immediate offset else Offset offset in
        entries := { tag; field; count; offset } :: !entries
  done;
  let entries = List.rev !entries in
  let next_ifd =
    match header.kind with
    | Tiff ->
        Endian.uint32 ~offset:0 header.byte_order next_ifd_buf
        |> Optint.Int63.of_int64
    | Bigtiff ->
        Endian.uint64 ~offset:0 header.byte_order next_ifd_buf
        |> Optint.Int63.of_int64
  in
  let data_offsets = get_dataset_offsets endian entries reader in
  let data_bytecounts = get_bytecounts endian entries reader in
  { entries; data_offsets; data_bytecounts; ro = reader; header; next_ifd }

let next_ifd t =
  if Optint.Int63.(equal zero t.next_ifd) then None
  else Some (v ~file_offset:t.next_ifd t.header t.ro)

let cache_all_entries (ifd : t) =
  let entries =
    List.map
      (fun (e : entry) ->
        match e.offset with
        | Immediate _ -> e
        | Read _ -> e
        | Offset _ ->
            let _bufs = read_entry_raw e ifd.ro in
            e)
      ifd.entries
  in
  { ifd with entries }

let write_entry entry writer =
  (* let field_size = field_byte_size entry.field in *)
  (* let file_offset = *)
  (*   match entry.offset with *)
  (*   | Immediate _ -> assert false *)
  (*   | Offset off -> off |> Optint.Int63.of_int64 *)
  (*   | Read (off, _) -> off *)
  (* in *)
  (* let length = (entry.count |> Int64.to_int) * field_size in *)
  (* let data = Cstruct.create length in *)

  (* (match entry.field with *)
  (* | Ascii -> *)
  (*     List.map (fun v -> Cstruct.get_char v 0) values *)
  (*     |> List.iteri (fun i v -> Cstruct.set_char data (i * field_size) v) *)
  (* | Byte -> *)
  (*     List.mapi (fun i v -> Cstruct.get_uint8 v (i * field_size)) values *)
  (*     |> List.iteri (fun i v -> Cstruct.set_uint8 data (i * field_size) v) *)
  (* | Short -> *)
  (*     List.map (Endian.uint16 endian) values *)
  (*     |> List.iteri (fun i v -> *)
  (*         Endian.set_uint16 ~offset:(i * field_size) endian data v) *)
  (* | Long -> *)
  (*     List.map (Endian.uint32 endian) values *)
  (*     |> List.iteri (fun i v -> *)
  (*         Endian.set_uint32 ~offset:(i * field_size) endian data v) *)
  (* | Double -> *)
  (*     List.map (Endian.double endian) values *)
  (*     |> List.iteri (fun i v -> *)
  (*         Endian.set_double ~offset:(i * field_size) endian data v) *)
  (* | _ -> *)
  (*     List.map (Endian.uint64 endian) values *)
  (*     |> List.iteri (fun i v -> *)
  (*         Endian.set_uint64 ~offset:(i * field_size) endian data v)); *)
  match entry.offset with
  | Immediate _ | Offset _ -> assert false
  | Read (file_offset, data) -> writer ~file_offset data

let write_ifd ~file_offset header writer (ifd : t) =
  let next_ifd_buf =
    Cstruct.create (match header.kind with Tiff -> 4 | Bigtiff -> 8)
  in
  (* Endian.set_uint64 Endian.Big next_ifd_buf 0L;  *)
  let endian = header.byte_order in
  let incr_offset = add_int file_offset in
  let size_buf = Cstruct.create 8 in
  let count = List.length ifd.entries in
  let write, _ =
    match header.kind with
    | Tiff -> (2, Endian.set_uint16 endian size_buf count)
    | Bigtiff -> (8, Endian.set_uint64 endian size_buf (count |> Int64.of_int))
  in
  writer ~file_offset [ size_buf; next_ifd_buf ];

  let entry_size = if header.kind = Tiff then 12 else 20 in
  let buf = Cstruct.create (entry_size * count) in
  List.iteri
    (fun i entry ->
      let base_offset = i * entry_size in
      Endian.set_uint16 ~offset:base_offset endian buf (entry.tag |> tag_to_int);
      Endian.set_uint16 ~offset:(base_offset + 2) endian buf
        (entry.field |> field_to_int);

      match header.kind with
      | Tiff -> (
          Endian.set_uint32 ~offset:(base_offset + 4) endian buf
            (entry.count |> Int64.to_int32);
          match (entry.offset, entry.field) with
          | Immediate imm, Byte ->
              Cstruct.set_uint8 buf (base_offset + 8) (imm |> Int64.to_int)
          | Immediate imm, Short when entry.count = 1L ->
              Endian.set_uint16 ~offset:(base_offset + 8) endian buf
                (Int64.to_int imm)
          | Immediate imm, Short when entry.count = 2L ->
              Endian.set_uint32 ~offset:(base_offset + 8) endian buf
                (Int64.to_int32 imm)
          | Immediate off, _ ->
              Endian.set_uint32 ~offset:(base_offset + 8) endian buf
                (off |> Int64.to_int32)
          | Read (off, _), _ ->
              Endian.set_uint32 ~offset:(base_offset + 8) endian buf
                (Optint.Int63.to_int32 off);
              write_entry entry writer
          | off, _ ->
              Error.raisef Error.Internal_error
                "Writing a non-immediate offset with no values: %a" pp_offset
                off)
      | Bigtiff -> (
          Endian.set_uint64 ~offset:(base_offset + 4) endian buf entry.count;
          match (entry.offset, entry.field) with
          | Immediate imm, Byte ->
              Cstruct.set_uint8 buf (base_offset + 12) (imm |> Int64.to_int)
          | Immediate imm, Short when entry.count = 1L ->
              Endian.set_uint16 ~offset:(base_offset + 12) endian buf
                (Int64.to_int imm)
          | Immediate imm, Short ->
              Endian.set_uint64 ~offset:(base_offset + 12) endian buf imm
          | Immediate imm, Long ->
              Endian.set_uint32 ~offset:(base_offset + 12) endian buf
                (imm |> Int64.to_int32)
          | Immediate imm, _ ->
              Endian.set_uint64 ~offset:(base_offset + 12) endian buf imm
          | Read (off, _), _ ->
              Endian.set_uint64 ~offset:(base_offset + 12) endian buf
                (Optint.Int63.to_int64 off);
              write_entry entry writer
          | off, _ ->
              Error.raisef Error.Internal_error
                "Writing a non-immediate offset with no values: %a" pp_offset
                off))
    ifd.entries;
  writer ~file_offset:(incr_offset write) [ buf ]

let write_raw_ifd ~file_offset header writer entries =
  let endian = header.byte_order in
  let incr_offset = add_int file_offset in
  let size_buf = Cstruct.create 8 in
  let count = List.length entries in
  let write, _ =
    match header.kind with
    | Tiff -> (2, Endian.set_uint16 endian size_buf count)
    | Bigtiff -> (8, Endian.set_uint64 endian size_buf (count |> Int64.of_int))
  in
  writer ~file_offset [ size_buf ];

  let entry_size = if header.kind = Tiff then 12 else 20 in
  let buf = Cstruct.create (entry_size * count) in
  List.iteri
    (fun i entry ->
      let base_offset = i * entry_size in
      Endian.set_uint16 ~offset:base_offset endian buf (entry.tag |> tag_to_int);
      Endian.set_uint16 ~offset:(base_offset + 2) endian buf
        (entry.field |> field_to_int);

      match header.kind with
      | Tiff -> (
          Endian.set_uint32 ~offset:(base_offset + 4) endian buf
            (entry.count |> Int64.to_int32);
          match (entry.offset, entry.field) with
          | Immediate imm, Byte ->
              Cstruct.set_uint8 buf (base_offset + 8) (imm |> Int64.to_int)
          | Immediate imm, Short when entry.count = 1L ->
              Endian.set_uint16 ~offset:(base_offset + 8) endian buf
                (Int64.to_int imm)
          | Immediate imm, Short when entry.count = 2L ->
              Endian.set_uint32 ~offset:(base_offset + 8) endian buf
                (Int64.to_int32 imm)
          | Read (off, _), _ ->
              Endian.set_uint32 ~offset:(base_offset + 8) endian buf
                (Optint.Int63.to_int32 off);
              write_entry entry writer
          | _ -> assert false)
      | Bigtiff -> (
          Endian.set_uint64 ~offset:(base_offset + 4) endian buf entry.count;
          match (entry.offset, entry.field) with
          | Immediate imm, Byte ->
              Cstruct.set_uint8 buf (base_offset + 12) (imm |> Int64.to_int)
          | Immediate imm, Short when entry.count = 1L ->
              Endian.set_uint16 ~offset:(base_offset + 12) endian buf
                (Int64.to_int imm)
          | Immediate imm, Short ->
              Endian.set_uint64 ~offset:(base_offset + 12) endian buf imm
          | Immediate imm, Long ->
              Endian.set_uint32 ~offset:(base_offset + 12) endian buf
                (imm |> Int64.to_int32)
          | Read (off, _), _ ->
              Endian.set_uint64 ~offset:(base_offset + 12) endian buf
                (Optint.Int63.to_int64 off);
              write_entry entry writer
          | _ -> assert false))
    entries;
  writer ~file_offset:(incr_offset write) [ buf ];
  (* Write next-IFD offset = 0 to mark "no further IFDs" *)
  let next_ifd_size = if header.kind = Tiff then 4 else 8 in
  let next_ifd_buf = Cstruct.create next_ifd_size in
  let next_ifd_offset = add_int (incr_offset write) (entry_size * count) in
  writer ~file_offset:next_ifd_offset [ next_ifd_buf ]

let v_of_entries entries data_offsets data_bytecounts header ro =
  {
    entries;
    data_offsets;
    data_bytecounts;
    header;
    ro;
    next_ifd = Optint.Int63.zero;
  }

let smallest_int_field_for value allowed =
  let fits = function
    | Short -> value <= 0xFFFF
    | Long -> value <= 0xFFFFFFFF
    | Long8 -> true
    | _ -> false
  in
  List.find fits allowed

let make_entry_raw field endian values =
  let byte_size = field_byte_size field in
  match values with
  | Ints vals ->
      List.map
        (fun v ->
          let buf = Cstruct.create byte_size in
          (match field with
          | Short -> Endian.set_uint16 ~offset:0 endian buf v
          | Long -> Endian.set_uint32 ~offset:0 endian buf (Int32.of_int v)
          | Long8 -> Endian.set_uint64 ~offset:0 endian buf (Int64.of_int v)
          | Byte -> Cstruct.set_uint8 buf 0 v
          | _ ->
              Error.raisef Error.Unsupported_feature
                "Unsupported field type: %a" pp_field field);
          buf)
        vals
  | Doubles vals ->
      List.map
        (fun v ->
          let buf = Cstruct.create byte_size in
          (match field with
          | Double -> Endian.set_double ~offset:0 endian buf v
          | _ ->
              Error.raisef Error.Unsupported_feature
                "Unsupported field type: %a" pp_field field);
          buf)
        vals
  | String s -> (
      match field with
      | Ascii ->
          let s = s ^ "\000" in
          List.init (String.length s) (fun i ->
              let buf = Cstruct.create byte_size in
              Cstruct.set_char buf 0 s.[i];
              buf)
      | _ ->
          Error.raisef Error.Unsupported_feature "Unsupported field type: %a"
            pp_field field)
  | _ ->
      Error.raisef Error.Unsupported_feature "Unsupported field type: %a"
        pp_field field

(** Packs multiple SHORT values into an inline TIFF field, respecting byte order
    and the size of the value/offset slot. *)
let pack_inline_shorts kind endian vals =
  let size = match kind with Tiff -> 4 | Bigtiff -> 8 in
  let buf = Cstruct.create size in
  List.iteri
    (fun i value -> Endian.set_uint16 ~offset:(i * 2) endian buf value)
    vals;
  match (kind, endian) with
  | Tiff, Endian.Little -> Cstruct.LE.get_uint32 buf 0 |> Int64.of_int32
  | Tiff, Endian.Big -> Cstruct.BE.get_uint32 buf 0 |> Int64.of_int32
  | Bigtiff, Endian.Little -> Cstruct.LE.get_uint64 buf 0
  | Bigtiff, Endian.Big -> Cstruct.BE.get_uint64 buf 0

let make_entry ?(kind = Tiff) endian file_offset tag values =
  let count =
    (match values with
      | String x -> String.length x + 1
      | Rationals x -> List.length x
      | Doubles x -> List.length x
      | Ints x -> List.length x)
    |> Int64.of_int
  in
  let allowed_fields = tag_to_fields tag in
  let field =
    match allowed_fields with
    | [ field ] -> field
    | [] -> Error.raise_error Error.Unsupported_feature "Unknown field for tag"
    | _ -> (
        match values with
        | Ints (v :: rest) ->
            let largest = List.fold_left Int.max v rest in
            smallest_int_field_for largest allowed_fields
        | _ ->
            Error.raise_error Error.Unsupported_feature
              "Cannot determine field for non-int multi-field tag")
  in

  (* Store values inline when they fit, packing multiple SHORT values as needed. *)
  let is_immediate =
    if field = Short then
      match kind with
      | Tiff -> is_immediate_raw ~count field
      | Bigtiff -> is_immediate_raw_big ~count field
    else
      count = 1L
      &&
      match kind with
      | Tiff -> is_immediate_raw ~count field
      | Bigtiff -> is_immediate_raw_big ~count field
  in
  let offset =
    if is_immediate then
      match (field, values) with
      | Short, Ints vals when List.length vals > 1 ->
          Immediate (pack_inline_shorts kind endian vals)
      | _, Ints (v :: _) -> Immediate (Int64.of_int v)
      | _ -> assert false
    else
      Read (Optint.Int63.of_int file_offset, make_entry_raw field endian values)
  in
  let entry = { tag; field; count; offset } in
  let file_offset =
    if is_immediate then file_offset
    else file_offset + (Int64.to_int count * field_byte_size field)
  in

  (entry, file_offset)
