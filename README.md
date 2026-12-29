# sml-netpbm

[![CI](https://github.com/sjqtentacles/sml-netpbm/actions/workflows/ci.yml/badge.svg)](https://github.com/sjqtentacles/sml-netpbm/actions/workflows/ci.yml)

A codec for the [Netpbm](https://netpbm.sourceforge.net/doc/) image
formats — **PBM** (bitmap), **PGM** (grayscale), and **PPM** (color) — in
pure Standard ML, covering both the **ASCII** ("plain", magic `P1`/`P2`/`P3`)
and **binary** ("raw", magic `P4`/`P5`/`P6`) variants of each.

No dependencies, no FFI, threads, clock, or randomness: the same input
always produces the same output under **MLton** and **Poly/ML**. Decoders
are total — malformed input, the wrong magic for the entry point used, or
an unsupported maxval all yield `NONE` rather than raising. The encoders
raise `Invalid` for an image record that is not valid (bad dimensions or
maxval, wrong `pixels` length, or a sample above `maxval`).

Netpbm files are a 2-byte magic number, then whitespace-separated ASCII
decimal header fields (width, height, and — for PGM/PPM only — maxval),
where `#` starts a comment running to end-of-line (comments count as
whitespace and may appear between any two header fields). PBM has no
maxval field: its samples are always a single bit. After the header:

- **ASCII** (`P1`/`P2`/`P3`): samples as whitespace-separated ASCII
  decimal digits. PBM's `0`/`1` bits need no separating whitespace, since
  each is a complete token on its own.
- **Binary** (`P4`/`P5`/`P6`): exactly one whitespace byte after the last
  header field, then raw sample bytes with no further delimiters — PBM
  packs 8 pixels per byte, **MSB first**, each row padded out to a whole
  byte; PGM/PPM store one byte per sample (PPM interleaved R,G,B).

## Scope

- **8-bit samples only**: `maxval` must be in `1..255` (one byte per
  PGM/PPM sample on the wire). 16-bit (2-byte) samples are not supported
  and decode to `NONE`.
- `pixels` always stores **one byte per sample** regardless of variant:
  PBM pixels are `0` (white) or `1` (black) — Netpbm's bit convention —
  PGM samples are `0..maxval`, PPM samples are `0..maxval` per channel,
  interleaved as R,G,B per pixel.
- Binary-raster sample values greater than the declared `maxval`, and
  header/raster truncation, are rejected (`NONE`) rather than silently
  accepted.

## API

```sml
signature NETPBM =
sig
  datatype format = PBM | PGM | PPM
  exception Invalid of string         (* encoders only *)

  type image =
    { format : format
    , width  : int
    , height : int
    , maxval : int                    (* 1 for PBM; 1..255 for PGM/PPM *)
    , pixels : Word8Vector.vector      (* 1 byte/pixel PBM+PGM, 3 (RGB) for PPM *)
    }

  val decodeAscii  : Word8Vector.vector -> image option  (* P1/P2/P3 only *)
  val decodeBinary : Word8Vector.vector -> image option  (* P4/P5/P6 only *)
  val decode       : Word8Vector.vector -> image option  (* dispatches on magic *)
  val encodeAscii  : image -> Word8Vector.vector
  val encodeBinary : image -> Word8Vector.vector
end
```

## Example

Running [`examples/demo.sml`](examples/demo.sml) with `make example` builds
one small fixed image per format — a 7x7 PBM "plus sign", an 8x4 PGM
gradient, and a 6x3 PPM color swatch — round-trips each through both
variants, and prints an ASCII-art rendering of the bitmap:

```
PBM (bitmap): 7x7, maxval=1
  ascii  round-trip lossless: true  (105 bytes)
  binary round-trip lossless: true  (14 bytes)
  decode-dispatch matches both: true
PGM (grayscale): 8x4, maxval=255
  ascii  round-trip lossless: true  (123 bytes)
  binary round-trip lossless: true  (43 bytes)
  decode-dispatch matches both: true
PPM (color): 6x3, maxval=255
  ascii  round-trip lossless: true  (203 bytes)
  binary round-trip lossless: true  (65 bytes)
  decode-dispatch matches both: true

PBM plus-sign bitmap ('#' = 1/black, '.' = 0/white):
  ...#...
  ...#...
  ...#...
  #######
  ...#...
  ...#...
  ...#...
```

Output is byte-identical under MLton and Poly/ML.

## Build & test

Requires [MLton](http://mlton.org/) and/or [Poly/ML](https://polyml.org/).

```sh
make test        # build + run the suite under MLton
make test-poly   # run the suite under Poly/ML
make all-tests   # both, plus the byte-identical gate
make example     # build + run the demo
make clean
```

## Installing with smlpkg

```sh
smlpkg add github.com/sjqtentacles/sml-netpbm
smlpkg sync
```

Reference `lib/github.com/sjqtentacles/sml-netpbm/netpbm.mlb` from your own
`.mlb` (MLton / MLKit), or feed `sources.mlb` to `tools/polybuild` (Poly/ML).

## Layout

```
sml.pkg                                   smlpkg manifest (no dependencies)
Makefile                                  MLton + Poly/ML targets
.github/workflows/ci.yml                  CI: MLton + Poly/ML
lib/github.com/sjqtentacles/sml-netpbm/
  netpbm.sig   NETPBM signature
  netpbm.sml   header/token parser, ASCII + binary raster codecs
  sources.mlb  ordered source list
  netpbm.mlb   public basis
examples/
  demo.sml     builds PBM/PGM/PPM fixtures and round-trips both variants
test/
  harness.sml  shared assertion harness
  test.sml     round trips, known-good vectors, header edge cases (265 checks)
  entry.sml / main.sml
tools/polybuild  Poly/ML build wrapper
```

## Tests

265 deterministic checks: encode-then-decode round trips for PBM/PGM/PPM
across both ASCII and binary variants at several shapes (square, tall,
wide, 1x1, byte-boundary-crossing PBM row widths, non-default `maxval`);
`decode`'s magic-number dispatch; the variant-specific entry points
rejecting the other variant's magic; hand-built known-good vectors
(a PBM ASCII checkerboard, and PBM binary rows with MSB-first bit packing
and padding-bit handling, verified independent of this codec's own
encoder); header parsing with comments and extra/mixed whitespace
interleaved between every field; and malformed-input rejection (bad/out-of-
range magic, zero dimensions, `maxval` of `0` or `>255`, truncated header
or raster, and samples exceeding the declared `maxval`). `make all-tests`
checks identical stdout under both compilers.

## License

MIT. See [LICENSE](LICENSE).
