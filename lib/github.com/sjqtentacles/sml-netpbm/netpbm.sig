(* netpbm.sig

   Pure-Standard-ML codec for the Netpbm image formats: PBM (bitmap), PGM
   (grayscale), and PPM (color) — each in both the ASCII ("plain", magic
   P1/P2/P3) and binary ("raw", magic P4/P5/P6) variants.

   Reference: https://netpbm.sourceforge.net/doc/pbm.html (and pgm.html,
   ppm.html), or the Wikipedia "Netpbm" article for a consolidated summary.

   A file is a 2-byte magic number ("P1".."P6"), then whitespace-separated
   ASCII decimal header fields (width, height, and — for PGM/PPM only —
   maxval), where `#` starts a comment that runs to end-of-line (CR or LF)
   and counts as whitespace, even directly after a number. Whitespace is
   blank, TAB, LF, VT, FF or CR. PBM has no maxval field (its samples are
   always 1 bit).
   After the header:

     - ASCII variants (P1/P2/P3): pixel samples as whitespace-separated
       ASCII decimal digits (PBM's 0/1 bits need no separating whitespace,
       since each is a single character).
     - Binary variants (P4/P5/P6): exactly one whitespace byte after the
       last header field, then raw sample bytes with no further
       delimiters — PBM packs 8 pixels per byte, MSB first, each row
       padded to a whole byte; PGM/PPM store one byte per sample.

   Scope: 8-bit samples only (maxval in 1..255, one byte per PGM/PPM
   sample on the wire) — 16-bit (2-byte) samples are not supported.
   `pixels` always stores one byte per sample regardless of variant: PBM
   pixels are 0 (white) or 1 (black) (Netpbm's bit convention), PGM/PPM
   samples are 0..maxval, PPM interleaved as R,G,B per pixel.

   Decoders are total: malformed input, wrong magic for the entry point
   used, unsupported maxval, or truncated data all yield `NONE`. Pure
   Basis, no FFI/threads/clock/randomness: identical output under MLton
   and Poly/ML for the same input. *)

signature NETPBM =
sig
  datatype format = PBM | PGM | PPM

  (* Raised by the encoders, with a reason, for an image that breaks the rules
     stated on `image`: non-positive dimensions, maxval out of range, a pixel
     vector of the wrong length, or a sample above maxval. *)
  exception Invalid of string

  type image =
    { format : format
    , width  : int
    , height : int
    , maxval : int   (* 1 for PBM; 1..255 for PGM/PPM *)
    , pixels : Word8Vector.vector
      (* row-major, top-to-bottom; 1 byte/pixel for PBM (0/1) and PGM
         (0..maxval), 3 bytes/pixel (R,G,B, each 0..maxval) for PPM *)
    }

  (* Decode an ASCII-variant (P1/P2/P3) stream. NONE if the magic is not
     P1/P2/P3 or the input is otherwise malformed. *)
  val decodeAscii  : Word8Vector.vector -> image option

  (* Decode a binary-variant (P4/P5/P6) stream. NONE if the magic is not
     P4/P5/P6 or the input is otherwise malformed. *)
  val decodeBinary : Word8Vector.vector -> image option

  (* Dispatches on the magic number to decodeAscii or decodeBinary. *)
  val decode : Word8Vector.vector -> image option

  (* Encode to the ASCII variant matching `#format` (P1/P2/P3). Raster lines
     are at most 70 characters long. Raises `Invalid`. *)
  val encodeAscii  : image -> Word8Vector.vector

  (* Encode to the binary variant matching `#format` (P4/P5/P6). Raises
     `Invalid`. *)
  val encodeBinary : image -> Word8Vector.vector
end
