# sml-ogg

[![CI](https://github.com/sjqtentacles/sml-ogg/actions/workflows/ci.yml/badge.svg)](https://github.com/sjqtentacles/sml-ogg/actions/workflows/ci.yml)

Ogg container **page parsing** for Standard ML. Scans a byte vector for `OggS`
capture patterns and splits it into pages, parses each page's fixed header
(version, flags, granule position, serial number, sequence number, CRC, and the
segment/lacing table), reassembles logical packets across page boundaries, and
validates page CRC-32 checksums.

## API

```sml
type page   = { header : Word8Vector.vector, body : Word8Vector.vector }
type header = { version : int, headerType : Word8.word, granulePos : LargeInt.int
              , serialNo : Word32.word, seqNo : Word32.word, crc : Word32.word
              , lacing : int list }

Ogg.capturePattern         (* the 4-byte "OggS" marker *)
Ogg.segment bytes          (* -> page list (skips junk between captures) *)
Ogg.pages bytes            (* alias for segment *)
Ogg.scan bytes             (* CRC-checked: {pages = (offset, page) list, skipped = (offset, length) list} *)

Ogg.parseHeader page       (* -> header (raises Subscript on a truncated header) *)
Ogg.isContinuation header  (* flag 0x01 *)
Ogg.isBeginOfStream header (* flag 0x02 *)
Ogg.isEndOfStream header   (* flag 0x04 *)

Ogg.pagesForSerial bytes serial   (* pages of one logical stream *)
Ogg.packets pageList              (* reassemble logical packets (255-continuation) *)

Ogg.crc bytes              (* Ogg CRC-32 (poly 0x04C11DB7, no reflection) *)
Ogg.checkCrc page          (* recompute with CRC field zeroed and compare *)
```

`segment` walks the stream: it finds the next `OggS` page, reads the
segment-count byte and that many lacing values, sums them to get the body
length, slices out the `header`/`body`, and continues from the end of the page.
It stops at a truncated last page. `segment` trusts what it finds; `scan` also
requires version 0 and a matching CRC, and resynchronises after damaged data.
`packets` then glues page bodies into logical packets: a lacing value of 255
continues the current packet into the next segment (and across page
boundaries), while any value < 255 terminates it. Each serial number is
reassembled separately, and a packet that lost a page (sequence gap or missing
continuation flag) is dropped rather than joined to unrelated bytes.

```sml
val pages = Ogg.segment bytes
val h     = Ogg.parseHeader (hd pages)
#serialNo h                               (* logical stream id *)
Ogg.packets pages                         (* logical packets, reassembled *)
Ogg.checkCrc (hd pages)                   (* true if the stored CRC matches *)
```

## Example

`make example` builds and runs [`examples/demo.sml`](examples/demo.sml), which
builds synthetic Ogg pages in memory, segments them out of a byte stream,
parses their headers, verifies each page's CRC-32, and reassembles logical
packets -- including one that spans a page boundary via the 255-byte lacing
continuation rule (output is byte-identical under MLton and Poly/ML):

```
Ogg capture pattern: "OggS"

Segmenting a synthetic byte stream:
  pages found = 4

Parsed headers:
  serial=1001 seq=0 granule=0 lacing=[5,3] begin=true end=false cont=false
  serial=1001 seq=1 granule=100 lacing=[4] begin=false end=true cont=false
  serial=2002 seq=0 granule=0 lacing=[255] begin=true end=false cont=false
  serial=2002 seq=1 granule=500 lacing=[8] begin=false end=true cont=true

CRC check (each page's stored CRC recomputed and compared):
  checkCrc = true
  checkCrc = true
  checkCrc = true
  checkCrc = true

Pages for serial 1001: count = 2

Packets reassembled from serial 1001 (two short packets, no continuation):
  "OggEx" (5 bytes)
  "!!!" (3 bytes)
  "Done" (4 bytes)

Packets reassembled from serial 2002 (one packet spanning two pages via a 255-byte lacing continuation):
  263 bytes
```

## Scope and limitations

- **Container framing only.** This separates Ogg pages and reassembles logical
  packets; it does not decode any codec carried inside them (Vorbis, Opus,
  FLAC-in-Ogg, etc.).
- The CRC uses the Ogg variant (MSB-first, polynomial `0x04C11DB7`, no
  input/output reflection, no final XOR); `checkCrc` zeroes the 4 CRC bytes
  before recomputing, per the spec.
- `parseHeader` assumes a well-formed fixed header; a header byte vector shorter
  than `27 + segmentCount` raises `Subscript`.

## Installing with smlpkg

```sh
smlpkg add github.com/sjqtentacles/sml-ogg
smlpkg sync
```

Reference from your `.mlb`:

```
lib/github.com/sjqtentacles/sml-ogg/ogg.mlb
```

## Building and testing

```sh
make test        # MLton
make test-poly   # Poly/ML
make all-tests   # both
make clean
```

## Project layout

```
sml.pkg
Makefile
lib/github.com/sjqtentacles/sml-ogg/
  ogg.sig
  ogg.sml      OggS page scanning, header parsing, packet reassembly, CRC-32
  ogg.mlb
examples/
  demo.sml     synthetic pages: segment, parseHeader, CRC, packet reassembly
test/
  test.sml     capture pattern, multi-page parse, headers, packets, CRC
```

## License

MIT. See [LICENSE](LICENSE).
