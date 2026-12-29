(* netpbm.sml

   Implementation of the NETPBM signature. See netpbm.sig for the grammar
   summary and scope (8-bit samples, maxval 1..255). Pure Basis; identical
   output under MLton and Poly/ML. *)

structure Netpbm :> NETPBM =
struct
  structure W8  = Word8
  structure W8V = Word8Vector
  structure W8A = Word8Array

  datatype format = PBM | PGM | PPM

  type image =
    { format : format, width : int, height : int, maxval : int
    , pixels : Word8Vector.vector }

  (* Any parse/structural problem raises this internally; every public entry
     point catches it (and any stray Basis exception, e.g. `Subscript`) and
     turns it into `NONE`, keeping the decoders total. *)
  exception Malformed

  (* Raised by the encoders for an image record that is not valid. *)
  exception Invalid of string

  fun b2i (b : W8.word) = W8.toInt b
  fun i2b (i : int) : W8.word = W8.fromInt i

  (* The format pages list only blank, TAB, CR and LF; VT and FF are accepted
     too, as C's isspace and other readers do. *)
  fun isWs (c : W8.word) =
    c = 0wx20 (* space *) orelse (c >= 0wx09 andalso c <= 0wx0D)
    (* TAB, LF, VT, FF, CR *)

  (* Index of the CR or LF ending the comment that contains `j`. *)
  fun commentEnd (v : W8V.vector, j) =
    if j >= W8V.length v orelse W8V.sub (v, j) = 0wx0A orelse W8V.sub (v, j) = 0wx0D
    then j else commentEnd (v, j + 1)

  (* Skip whitespace and `#`..end-of-line comments (both count as
     whitespace in a Netpbm header/ASCII raster). *)
  fun skipWs (v : W8V.vector, i) =
    let val n = W8V.length v in
      if i >= n then i
      else
        let val c = W8V.sub (v, i) in
          if isWs c then skipWs (v, i + 1)
          else if c = 0wx23 (* '#' *) then skipWs (v, commentEnd (v, i + 1))
          else i
        end
    end

  (* Read the next unsigned decimal number starting at or after `i`, returning
     it with the position just after its last digit. The digits must be followed
     by whitespace, a comment or end-of-input. Bounded to the 32-bit range so
     MLton (32-bit int) and Poly/ML (63-bit int) reject the same inputs. *)
  fun intTok (v : W8V.vector, i) =
    let
      val n = W8V.length v
      val start = skipWs (v, i)
      fun isDigit c = c >= 0wx30 andalso c <= 0wx39
      fun go (j, acc) =
        if j >= n then (acc, j)
        else
          let val c = W8V.sub (v, j) in
            if isDigit c then
              let val dig = b2i c - 0x30 in
                if acc > (2147483647 - dig) div 10 then raise Malformed
                else go (j + 1, acc * 10 + dig)
              end
            else if isWs c orelse c = 0wx23 (* '#' *) then (acc, j)
            else raise Malformed
          end
    in
      if start < n andalso isDigit (W8V.sub (v, start)) then go (start, 0)
      else raise Malformed
    end

  (* ---------------- header ---------------- *)

  type header = { kind : char, width : int, height : int, maxval : int, pos : int }

  fun isAsciiKind k = k = #"1" orelse k = #"2" orelse k = #"3"
  fun isBinaryKind k = k = #"4" orelse k = #"5" orelse k = #"6"
  fun formatOfKind k =
    case k of
      #"1" => PBM | #"4" => PBM
    | #"2" => PGM | #"5" => PGM
    | #"3" => PPM | #"6" => PPM
    | _ => raise Malformed

  fun readHeader (v : W8V.vector) : header =
    let
      val () = if W8V.length v < 2 then raise Malformed else ()
      val c0 = W8V.sub (v, 0)
      val c1 = W8V.sub (v, 1)
      val () = if c0 <> 0wx50 (* 'P' *) then raise Malformed else ()
      val () = if c1 < 0wx31 orelse c1 > 0wx36 then raise Malformed else () (* '1'..'6' *)
      val kind = Char.chr (b2i c1)
      val (width, p1) = intTok (v, 2)
      val (height, p2) = intTok (v, p1)
      val () = if width <= 0 orelse height <= 0 then raise Malformed else ()
      val isPbm = kind = #"1" orelse kind = #"4"
      val (maxval, pos) =
        if isPbm then (1, p2)
        else
          let
            val (m, p3) = intTok (v, p2)
            val () = if m <= 0 orelse m > 255 then raise Malformed else ()
          in (m, p3) end
    in { kind = kind, width = width, height = height, maxval = maxval, pos = pos } end

  (* ---------------- ASCII raster ---------------- *)

  (* Every plain sample takes at least one byte, so an input too short for `n`
     of them is rejected before the output array is allocated. *)
  fun checkRoom (v, startPos, n) =
    if n > W8V.length v - startPos then raise Malformed else ()

  (* PBM ASCII bits need no separating whitespace (each digit is a complete
     token by itself), so they're read one character at a time rather than
     with `intTok`. *)
  fun readAsciiBits (v, startPos, n) =
    let
      val () = checkRoom (v, startPos, n)
      val arr = W8A.array (n, 0w0 : W8.word)
      fun loop (k, pos) =
        if k >= n then ()
        else
          let
            val p = skipWs (v, pos)
            val () = if p >= W8V.length v then raise Malformed else ()
            val c = W8V.sub (v, p)
          in
            if c = 0wx30 (* '0' *) then (W8A.update (arr, k, 0w0); loop (k + 1, p + 1))
            else if c = 0wx31 (* '1' *) then (W8A.update (arr, k, 0w1); loop (k + 1, p + 1))
            else raise Malformed
          end
      val () = loop (0, startPos)
    in W8A.vector arr end

  fun readAsciiSamples (v, startPos, n, maxval) =
    let
      val () = checkRoom (v, startPos, n)
      val arr = W8A.array (n, 0w0 : W8.word)
      fun loop (k, pos) =
        if k >= n then ()
        else
          let
            val (value, pos') = intTok (v, pos)
            val () = if value > maxval then raise Malformed else ()
          in W8A.update (arr, k, i2b value); loop (k + 1, pos') end
      val () = loop (0, startPos)
    in W8A.vector arr end

  fun decodeAsciiCore (v : W8V.vector) : image =
    let
      val h = readHeader v
      val () = if not (isAsciiKind (#kind h)) then raise Malformed else ()
      val fmt = formatOfKind (#kind h)
      val w = #width h and ht = #height h and mv = #maxval h
      val pixels =
        case fmt of
          PBM => readAsciiBits (v, #pos h, w * ht)
        | PGM => readAsciiSamples (v, #pos h, w * ht, mv)
        | PPM => readAsciiSamples (v, #pos h, 3 * w * ht, mv)
    in { format = fmt, width = w, height = ht, maxval = mv, pixels = pixels } end

  fun decodeAscii (v : W8V.vector) : image option =
    SOME (decodeAsciiCore v) handle _ => NONE

  (* ---------------- binary raster ---------------- *)

  fun decodeBinaryCore (v : W8V.vector) : image =
    let
      val h = readHeader v
      val () = if not (isBinaryKind (#kind h)) then raise Malformed else ()
      val fmt = formatOfKind (#kind h)
      val w = #width h and ht = #height h and mv = #maxval h
      (* a comment glued to the last header number ends at its CR/LF, which is
         then the single separator byte *)
      val sepPos =
        if #pos h < W8V.length v andalso W8V.sub (v, #pos h) = 0wx23 (* '#' *)
        then commentEnd (v, #pos h) else #pos h
      val () = if sepPos >= W8V.length v then raise Malformed else ()
      val () = if not (isWs (W8V.sub (v, sepPos))) then raise Malformed else ()
      val rasterStart = sepPos + 1
      val n = W8V.length v
      val pixels =
        case fmt of
          PBM =>
            let
              val rowBytes = (w + 7) div 8
              val () = if rasterStart + rowBytes * ht > n then raise Malformed else ()
              val arr = W8A.array (w * ht, 0w0 : W8.word)
              fun bitAt (row, col) =
                let
                  val byteIdx = rasterStart + row * rowBytes + col div 8
                  val bitIdx = 7 - (col mod 8) (* MSB first *)
                  val byte = W8V.sub (v, byteIdx)
                in W8.andb (W8.>> (byte, Word.fromInt bitIdx), 0w1) end
              fun loop k =
                if k >= w * ht then ()
                else (W8A.update (arr, k, bitAt (k div w, k mod w)); loop (k + 1))
              val () = loop 0
            in W8A.vector arr end
        | PGM =>
            let
              val need = w * ht
              val () = if rasterStart + need > n then raise Malformed else ()
              val out = W8V.tabulate (need, fn k => W8V.sub (v, rasterStart + k))
              val () = if W8V.exists (fn b => b2i b > mv) out then raise Malformed else ()
            in out end
        | PPM =>
            let
              val need = 3 * w * ht
              val () = if rasterStart + need > n then raise Malformed else ()
              val out = W8V.tabulate (need, fn k => W8V.sub (v, rasterStart + k))
              val () = if W8V.exists (fn b => b2i b > mv) out then raise Malformed else ()
            in out end
    in { format = fmt, width = w, height = ht, maxval = mv, pixels = pixels } end

  fun decodeBinary (v : W8V.vector) : image option =
    SOME (decodeBinaryCore v) handle _ => NONE

  (* ---------------- dispatch ---------------- *)

  fun decode (v : W8V.vector) : image option =
    if W8V.length v < 2 orelse W8V.sub (v, 0) <> 0wx50 then NONE
    else
      let val c1 = W8V.sub (v, 1) in
        if c1 >= 0wx31 andalso c1 <= 0wx33 then decodeAscii v
        else if c1 >= 0wx34 andalso c1 <= 0wx36 then decodeBinary v
        else NONE
      end

  (* ---------------- encode ---------------- *)

  fun channelsOf PPM = 3 | channelsOf _ = 1

  fun validateImage ({ format, width, height, maxval, pixels } : image) =
    let
      fun need ok msg = if ok then () else raise Invalid msg
      val () = need (width > 0 andalso height > 0) "width and height must be positive"
      val () =
        case format of
          PBM => need (maxval = 1) "maxval of a PBM must be 1"
        | _ => need (maxval > 0 andalso maxval <= 255) "maxval must be in 1..255"
      (* the product may not fit an int *)
      val samples = IntInf.fromInt (channelsOf format) * IntInf.fromInt width
                    * IntInf.fromInt height
      val () = need (IntInf.fromInt (W8V.length pixels) = samples)
                 "pixels does not hold width * height samples"
      val () = need (not (W8V.exists (fn b => b2i b > maxval) pixels))
                 "sample exceeds maxval"
    in () end

  fun encodeAscii (img as { format, width, height, maxval, pixels } : image) : W8V.vector =
    let
      val () = validateImage img
      val magic = case format of PBM => "P1" | PGM => "P2" | PPM => "P3"
      val header =
        magic ^ "\n" ^ Int.toString width ^ " " ^ Int.toString height ^ "\n"
        ^ (case format of PBM => "" | _ => Int.toString maxval ^ "\n")
      val perRow = channelsOf format * width
      fun sampleStr k =
        case format of
          PBM => if b2i (W8V.sub (pixels, k)) = 0 then "0" else "1"
        | _ => Int.toString (b2i (W8V.sub (pixels, k)))
      val total = W8V.length pixels
      (* Each image row starts a new line, and is broken further so that no
         line exceeds the 70 characters the plain formats allow. `col` is the
         length of the line so far. *)
      fun go (k, col, acc) =
        if k >= total then String.concat (List.rev ("\n" :: acc))
        else
          let val s = sampleStr k in
            if k = 0 then go (1, size s, [s])
            else if k mod perRow = 0 orelse col + 1 + size s > 70
            then go (k + 1, size s, s :: "\n" :: acc)
            else go (k + 1, col + 1 + size s, s :: " " :: acc)
          end
    in Byte.stringToBytes (header ^ go (0, 0, [])) end

  fun encodeBinary (img as { format, width, height, maxval, pixels } : image) : W8V.vector =
    let
      val () = validateImage img
      val magic = case format of PBM => "P4" | PGM => "P5" | PPM => "P6"
      val header =
        magic ^ "\n" ^ Int.toString width ^ " " ^ Int.toString height ^ "\n"
        ^ (case format of PBM => "" | _ => Int.toString maxval ^ "\n")
      val headerBytes = Byte.stringToBytes header
      val body =
        case format of
          PBM =>
            let
              val rowBytes = (width + 7) div 8
              val arr = W8A.array (rowBytes * height, 0w0 : W8.word)
              fun setBit (row, col) =
                if b2i (W8V.sub (pixels, row * width + col)) <> 0 then
                  let
                    val byteIdx = row * rowBytes + col div 8
                    val bitIdx = 7 - (col mod 8)
                    val cur = W8A.sub (arr, byteIdx)
                  in W8A.update (arr, byteIdx, W8.orb (cur, W8.<< (0w1, Word.fromInt bitIdx))) end
                else ()
              fun loop k =
                if k >= width * height then ()
                else (setBit (k div width, k mod width); loop (k + 1))
              val () = loop 0
            in W8A.vector arr end
        | PGM => pixels
        | PPM => pixels
    in W8V.concat [headerBytes, body] end
end
