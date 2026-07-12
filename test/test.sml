(* Tests for sml-netpbm: PBM/PGM/PPM, ASCII and binary variants.

   Reference: https://netpbm.sourceforge.net/doc/pbm.html (pgm.html,
   ppm.html) for the format grammar (magic, whitespace/comment rules,
   maxval, raster layout, MSB-first bit packing for PBM). *)

structure Tests =
struct
  open Harness
  structure W8V = Word8Vector
  open Netpbm

  fun w8vToIntList v = List.map Word8.toInt (W8V.foldr (op ::) [] v)
  fun checkPixels name (expected, actual) =
    checkIntList name (w8vToIntList expected, w8vToIntList actual)

  fun formatName PBM = "PBM" | formatName PGM = "PGM" | formatName PPM = "PPM"

  (* ---------------- deterministic test-image builders ---------------- *)

  fun pbmImage (w, h) : image =
    { format = PBM, width = w, height = h, maxval = 1
    , pixels = W8V.tabulate (w * h,
        fn k => let val x = k mod w val y = k div w
                in Word8.fromInt ((x + y) mod 2) end) }

  fun pgmImage (w, h) : image =
    { format = PGM, width = w, height = h, maxval = 255
    , pixels = W8V.tabulate (w * h,
        fn k => let val x = k mod w val y = k div w
                in Word8.fromInt ((x * 37 + y * 53) mod 256) end) }

  fun ppmImage (w, h) : image =
    { format = PPM, width = w, height = h, maxval = 255
    , pixels = W8V.tabulate (3 * w * h,
        fn k =>
          let val px = k div 3 val ch = k mod 3
              val x = px mod w val y = px div w
          in
            Word8.fromInt
              (case ch of
                 0 => (x * 29 + y * 13) mod 256
               | 1 => (x * 61 + y * 3) mod 256
               | _ => (x * 5 + y * 71) mod 256)
          end) }

  (* small maxval variants, to exercise maxval < 255 *)
  fun pgmImageLowMax (w, h) : image =
    { format = PGM, width = w, height = h, maxval = 15
    , pixels = W8V.tabulate (w * h,
        fn k => let val x = k mod w val y = k div w
                in Word8.fromInt ((x + y * 3) mod 16) end) }

  (* ---------------- round-trip checks ---------------- *)

  fun checkImageEq name (expected : image, actual : image) =
    ( check (name ^ ": format") (#format expected = #format actual)
    ; checkInt (name ^ ": width") (#width expected, #width actual)
    ; checkInt (name ^ ": height") (#height expected, #height actual)
    ; checkInt (name ^ ": maxval") (#maxval expected, #maxval actual)
    ; checkPixels (name ^ ": pixels") (#pixels expected, #pixels actual)
    )

  fun roundTripAscii name img =
    case decodeAscii (encodeAscii img) of
      NONE => check (name ^ " ascii: decodes") false
    | SOME d => checkImageEq (name ^ " ascii") (img, d)

  fun roundTripBinary name img =
    case decodeBinary (encodeBinary img) of
      NONE => check (name ^ " binary: decodes") false
    | SOME d => checkImageEq (name ^ " binary") (img, d)

  fun roundTripBoth name img = (roundTripAscii name img; roundTripBinary name img)

  fun runAll () =
    let
      (* --------------------- round trips: all 3 formats x 2 variants ---- *)
      val () = section "round trip: PBM (bitmap)"
      val () = roundTripBoth "1x1 PBM" (pbmImage (1, 1))
      val () = roundTripBoth "4x4 PBM" (pbmImage (4, 4))
      val () = roundTripBoth "8x8 PBM" (pbmImage (8, 8))
      val () = roundTripBoth "10x3 PBM (row needs padding bits)" (pbmImage (10, 3))
      val () = roundTripBoth "17x5 PBM (row spans 3 bytes)" (pbmImage (17, 5))
      val () = roundTripBoth "1x9 PBM (single column)" (pbmImage (1, 9))

      val () = section "round trip: PGM (grayscale)"
      val () = roundTripBoth "1x1 PGM" (pgmImage (1, 1))
      val () = roundTripBoth "4x4 PGM" (pgmImage (4, 4))
      val () = roundTripBoth "8x8 PGM" (pgmImage (8, 8))
      val () = roundTripBoth "6x10 PGM (non-square)" (pgmImage (6, 10))
      val () = roundTripBoth "5x5 PGM (maxval=15)" (pgmImageLowMax (5, 5))

      val () = section "round trip: PPM (color)"
      val () = roundTripBoth "1x1 PPM" (ppmImage (1, 1))
      val () = roundTripBoth "4x4 PPM" (ppmImage (4, 4))
      val () = roundTripBoth "8x8 PPM" (ppmImage (8, 8))
      val () = roundTripBoth "6x10 PPM (non-square)" (ppmImage (6, 10))

      (* --------------------- decode dispatch --------------------- *)
      val () = section "decode: dispatches on magic number"
      val () =
        case decode (encodeAscii (pgmImage (3, 2))) of
          SOME d => checkImageEq "decode dispatch: PGM ascii" (pgmImage (3, 2), d)
        | NONE => check "decode dispatch: PGM ascii decodes" false
      val () =
        case decode (encodeBinary (ppmImage (3, 2))) of
          SOME d => checkImageEq "decode dispatch: PPM binary" (ppmImage (3, 2), d)
        | NONE => check "decode dispatch: PPM binary decodes" false

      val () = section "decode: variant-specific entry points reject the other variant"
      val () = check "decodeBinary rejects ascii bytes (P2)"
                 (decodeBinary (encodeAscii (pgmImage (3, 2))) = NONE)
      val () = check "decodeAscii rejects binary bytes (P5)"
                 (decodeAscii (encodeBinary (pgmImage (3, 2))) = NONE)
      val () = check "decodeBinary rejects ascii bytes (P1)"
                 (decodeBinary (encodeAscii (pbmImage (3, 2))) = NONE)
      val () = check "decodeAscii rejects binary bytes (P4)"
                 (decodeAscii (encodeBinary (pbmImage (3, 2))) = NONE)

      (* --------------------- known-good hand-constructed vectors -------- *)
      val () = section "decode: known-good hand-built vectors"

      (* PBM ASCII, 3x3 checkerboard (Netpbm doc convention: 1 = black).
         Bits with no separating whitespace within a row, per the spec's
         "characters may be separated by an arbitrary amount of white
         space" allowance (i.e. none is required). *)
      val pbmAsciiBytes =
        Byte.stringToBytes "P1\n3 3\n101\n010\n101\n"
      val () =
        case decodeAscii pbmAsciiBytes of
          NONE => check "PBM ascii checkerboard decodes" false
        | SOME d =>
            ( check "PBM ascii checkerboard: format" (#format d = PBM)
            ; checkInt "PBM ascii checkerboard: width" (3, #width d)
            ; checkInt "PBM ascii checkerboard: height" (3, #height d)
            ; checkInt "PBM ascii checkerboard: maxval" (1, #maxval d)
            ; checkPixels "PBM ascii checkerboard: pixels"
                (W8V.fromList (map Word8.fromInt [1,0,1, 0,1,0, 1,0,1]), #pixels d)
            )

      (* PBM binary, 1 row of 8 pixels "10101010" packed MSB-first into a
         single byte 0xAA -- hand-computed, independent of our own encoder. *)
      val pbmBinaryRow8 =
        W8V.concat [Byte.stringToBytes "P4\n8 1\n", W8V.fromList [0wxAA]]
      val () =
        case decodeBinary pbmBinaryRow8 of
          NONE => check "PBM binary 8-bit row decodes" false
        | SOME d =>
            checkPixels "PBM binary 8-bit row: pixels (10101010)"
              (W8V.fromList (map Word8.fromInt [1,0,1,0,1,0,1,0]), #pixels d)

      (* PBM binary, width=10 (needs 2 bytes/row: 8 real bits + 2 padding
         bits in the second byte, which must be ignored). Row bits:
         1111111100 -> byte0 = 0xFF, byte1's top 2 bits = 00, rest padding
         (set padding bits to 1 to prove they're ignored: byte1 = 0x3F). *)
      val pbmBinaryPadded =
        W8V.concat [Byte.stringToBytes "P4\n10 1\n", W8V.fromList [0wxFF, 0wx3F]]
      val () =
        case decodeBinary pbmBinaryPadded of
          NONE => check "PBM binary padded row decodes" false
        | SOME d =>
            checkPixels "PBM binary padded row: pixels (ignore pad bits)"
              (W8V.fromList (map Word8.fromInt [1,1,1,1,1,1,1,1,0,0]), #pixels d)

      (* --------------------- header edge cases: comments + whitespace --- *)
      val () = section "decode: header comments and extra whitespace"

      (* comment lines interleaved between every header field *)
      val pgmWithComments =
        Byte.stringToBytes
          ("P2\n" ^ "# a comment right after the magic\n"
           ^ "  3   2  \n" (* width, height with extra whitespace *)
           ^ "# another comment\n"
           ^ "255\n"
           ^ "# comment before pixel data too\n"
           ^ "0 1 2\n3 4 5\n")
      val () =
        case decodeAscii pgmWithComments of
          NONE => check "PGM with interleaved comments decodes" false
        | SOME d =>
            ( checkInt "PGM w/ comments: width" (3, #width d)
            ; checkInt "PGM w/ comments: height" (2, #height d)
            ; checkInt "PGM w/ comments: maxval" (255, #maxval d)
            ; checkPixels "PGM w/ comments: pixels"
                (W8V.fromList (map Word8.fromInt [0,1,2,3,4,5]), #pixels d)
            )

      (* comment with no trailing newline before EOF is fine as long as it's
         not the last thing before required data; here it's mid-header. *)
      val ppmCommentTabsNewlines =
        Byte.stringToBytes
          ("P3\n2\t2\n#comment\n15\n0 0 0\t1 1 1\n2 2 2 3 3 3\n")
      val () =
        case decodeAscii ppmCommentTabsNewlines of
          NONE => check "PPM with tabs/newlines and comment decodes" false
        | SOME d =>
            ( checkInt "PPM w/ tabs: width" (2, #width d)
            ; checkInt "PPM w/ tabs: height" (2, #height d)
            ; checkInt "PPM w/ tabs: maxval" (15, #maxval d)
            ; checkPixels "PPM w/ tabs: pixels"
                (W8V.fromList (map Word8.fromInt [0,0,0,1,1,1,2,2,2,3,3,3]), #pixels d)
            )

      (* --------------------- malformed input -> NONE --------------------- *)
      val () = section "decode: malformed / unsupported input -> NONE"
      val () = check "empty vector" (decode (W8V.fromList []) = NONE)
      val () = check "bad magic" (decode (Byte.stringToBytes "XX\n1 1\n255\n0\n") = NONE)
      val () = check "magic digit out of range (P7)" (decode (Byte.stringToBytes "P7\n1 1\n255\n0\n") = NONE)
      val () = check "zero width" (decode (Byte.stringToBytes "P2\n0 1\n255\n") = NONE)
      val () = check "zero height" (decode (Byte.stringToBytes "P2\n1 0\n255\n") = NONE)
      val () = check "maxval 0 rejected" (decode (Byte.stringToBytes "P2\n1 1\n0\n0\n") = NONE)
      val () = check "maxval > 255 rejected (16-bit samples unsupported)"
                 (decode (Byte.stringToBytes "P2\n1 1\n65535\n0\n") = NONE)
      val () = check "truncated ascii raster" (decode (Byte.stringToBytes "P2\n2 2\n255\n0 1 2\n") = NONE)
      val () = check "truncated binary raster"
                 (decode (W8V.concat [Byte.stringToBytes "P5\n2 2\n255\n", W8V.fromList [0w0,0w0]]) = NONE)
      val () = check "ascii sample exceeding maxval rejected"
                 (decode (Byte.stringToBytes "P2\n1 1\n10\n20\n") = NONE)
      val () = check "binary sample exceeding maxval rejected"
                 (decode (W8V.concat [Byte.stringToBytes "P5\n1 1\n10\n", W8V.fromList [0wx14]]) = NONE)
      val () = check "truncated header (missing maxval)" (decode (Byte.stringToBytes "P2\n1 1\n") = NONE)
      val () = check "truncated header (missing height)" (decode (Byte.stringToBytes "P1\n1\n0") = NONE)

      (* --------------------- encode: structural sanity --------------------- *)
      val () = section "encode: structural sanity"
      val asciiPgm = Byte.bytesToString (encodeAscii (pgmImage (2, 2)))
      val () = check "encodeAscii PGM starts with P2 magic"
                 (String.isPrefix "P2" asciiPgm)
      val binaryPpm = Byte.bytesToString (encodeBinary (ppmImage (2, 2)))
      val () = check "encodeBinary PPM starts with P6 magic"
                 (String.isPrefix "P6" binaryPpm)
      val asciiPbm = Byte.bytesToString (encodeAscii (pbmImage (2, 2)))
      val () = check "encodeAscii PBM starts with P1 magic"
                 (String.isPrefix "P1" asciiPbm)
      val binaryPbm = Byte.bytesToString (encodeBinary (pbmImage (2, 2)))
      val () = check "encodeBinary PBM starts with P4 magic"
                 (String.isPrefix "P4" binaryPbm)
      (* PBM has no maxval field in its header at all: header is exactly
         "P4\n2 2\n" (magic, dims, one separator byte) before raw bits. *)
      val () = check "encodeBinary PBM header has no maxval line"
                 (String.isPrefix "P4\n2 2\n" binaryPbm)
    in
      Harness.run ()
    end

  val run = runAll
end
