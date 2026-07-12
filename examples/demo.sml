(* sml-netpbm demo: build one small fixed image per format (PBM/PGM/PPM),
   round-trip each through both the ASCII and binary variants, and print a
   size comparison plus an ASCII-art rendering of the PBM bitmap.

   Everything is integer arithmetic over fixed patterns, so output is
   byte-identical under MLton and Poly/ML on every run. *)

structure N = Netpbm

fun bytesOf v = Word8Vector.length v

(* 7x7 "plus sign" bitmap: 1 = black, 0 = white (Netpbm's PBM convention). *)
val pbmW = 7 and pbmH = 7
val pbmImg : N.image =
  { format = N.PBM, width = pbmW, height = pbmH, maxval = 1
  , pixels =
      Word8Vector.tabulate (pbmW * pbmH,
        fn k =>
          let val x = k mod pbmW and y = k div pbmW
              val onCross = (x = pbmW div 2) orelse (y = pbmH div 2)
          in if onCross then 0w1 else 0w0 end)
  }

(* 8x4 horizontal grayscale gradient, maxval 255. *)
val pgmW = 8 and pgmH = 4
val pgmImg : N.image =
  { format = N.PGM, width = pgmW, height = pgmH, maxval = 255
  , pixels =
      Word8Vector.tabulate (pgmW * pgmH,
        fn k => Word8.fromInt ((k mod pgmW) * 255 div (pgmW - 1)))
  }

(* 6x3 RGB swatch: hue varies by column, a fixed value/lightness per row. *)
val ppmW = 6 and ppmH = 3
val ppmImg : N.image =
  { format = N.PPM, width = ppmW, height = ppmH, maxval = 255
  , pixels =
      Word8Vector.tabulate (3 * ppmW * ppmH,
        fn k =>
          let
            val px = k div 3 and ch = k mod 3
            val x = px mod ppmW and y = px div ppmW
            val base = x * 255 div (ppmW - 1)
          in
            Word8.fromInt
              (case (ch, y) of
                 (0, _) => base
               | (1, _) => (base + 85) mod 256
               | (_, _) => (base + 170) mod 256)
          end)
  }

fun report name img =
  let
    val asciiBytes = N.encodeAscii img
    val binaryBytes = N.encodeBinary img
    val asciiOk = N.decodeAscii asciiBytes = SOME img
    val binaryOk = N.decodeBinary binaryBytes = SOME img
    val dispatchOk =
      N.decode asciiBytes = SOME img andalso N.decode binaryBytes = SOME img
  in
    print
      ( name ^ ": " ^ Int.toString (#width img) ^ "x" ^ Int.toString (#height img)
      ^ ", maxval=" ^ Int.toString (#maxval img) ^ "\n"
      ^ "  ascii  round-trip lossless: " ^ Bool.toString asciiOk
      ^ "  (" ^ Int.toString (bytesOf asciiBytes) ^ " bytes)\n"
      ^ "  binary round-trip lossless: " ^ Bool.toString binaryOk
      ^ "  (" ^ Int.toString (bytesOf binaryBytes) ^ " bytes)\n"
      ^ "  decode-dispatch matches both: " ^ Bool.toString dispatchOk ^ "\n" )
  end

val () = report "PBM (bitmap)" pbmImg
val () = report "PGM (grayscale)" pgmImg
val () = report "PPM (color)" ppmImg

val () = print "\nPBM plus-sign bitmap ('#' = 1/black, '.' = 0/white):\n"
val () =
  List.app
    (fn y =>
       print
         ("  " ^ String.implode
                    (List.tabulate (pbmW, fn x =>
                       if Word8.toInt (Word8Vector.sub (#pixels pbmImg, y * pbmW + x)) = 1
                       then #"#" else #"."))
          ^ "\n"))
    (List.tabulate (pbmH, fn y => y))
