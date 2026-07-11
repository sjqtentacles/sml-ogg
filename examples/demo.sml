(* demo.sml - build synthetic Ogg pages entirely in memory (no files, no wall
   clock), parse their headers, verify CRCs, segment a byte stream into
   pages, and reassemble logical packets -- including one that spans a page
   boundary via the lacing table's 255-continuation rule. Deterministic:
   identical output on every run and both compilers. *)

structure O = Ogg

fun w8 i = Word8.fromInt i
fun bytesOfString s = List.map (w8 o Char.ord) (String.explode s)
fun repeat n c = String.implode (List.tabulate (n, fn _ => c))
fun vecToAscii v =
  String.implode (List.tabulate (Word8Vector.length v,
    fn i => Char.chr (Word8.toInt (Word8Vector.sub (v, i)))))

fun bytesLE (count, n) =
  let fun go (0, _) = []
        | go (k, x) = w8 (x mod 256) :: go (k - 1, x div 256)
  in go (count, n) end

(* Build a full page (fixed header + lacing table + body), computing and
   splicing in a correct CRC-32 via Ogg.crc (the field is zeroed while the
   checksum is computed, per the Ogg spec). *)
fun mkPage {flags, granule, serial, seq, laces, body} =
  let
    val bodyBytes = bytesOfString body
    fun assemble crcBytes =
      Word8Vector.fromList
        ([0wx4F, 0wx67, 0wx67, 0wx53, 0w0, w8 flags]
         @ bytesLE (8, granule) @ bytesLE (4, serial) @ bytesLE (4, seq)
         @ crcBytes @ [w8 (List.length laces)] @ List.map w8 laces @ bodyBytes)
    val c = O.crc (assemble [0w0, 0w0, 0w0, 0w0])
    fun byteOf shift = w8 (Word32.toInt (Word32.andb (Word32.>> (c, shift), 0wxFF)))
  in assemble [byteOf 0w0, byteOf 0w8, byteOf 0w16, byteOf 0w24] end

val page1 = mkPage {flags=0x02, granule=0,   serial=1001, seq=0, laces=[5,3], body="OggEx!!!"}
val page2 = mkPage {flags=0x04, granule=100, serial=1001, seq=1, laces=[4],   body="Done"}
val pageA = mkPage {flags=0x02, granule=0,   serial=2002, seq=0, laces=[255], body=repeat 255 #"x"}
val pageB = mkPage {flags=0x05, granule=500, serial=2002, seq=1, laces=[8],   body=repeat 8 #"y"}

val stream = Word8Vector.concat [page1, page2, pageA, pageB]

val () = print ("Ogg capture pattern: \"" ^ vecToAscii O.capturePattern ^ "\"\n\n")

val () = print "Segmenting a synthetic byte stream:\n"
val allPages = O.segment stream
val () = print ("  pages found = " ^ Int.toString (List.length allPages) ^ "\n")

val () = print "\nParsed headers:\n"
val () =
  List.app
    (fn pg =>
      let val h = O.parseHeader pg
      in print ("  serial=" ^ Int.toString (Word32.toInt (#serialNo h))
               ^ " seq=" ^ Int.toString (Word32.toInt (#seqNo h))
               ^ " granule=" ^ LargeInt.toString (#granulePos h)
               ^ " lacing=[" ^ String.concatWith "," (List.map Int.toString (#lacing h)) ^ "]"
               ^ " begin=" ^ Bool.toString (O.isBeginOfStream h)
               ^ " end=" ^ Bool.toString (O.isEndOfStream h)
               ^ " cont=" ^ Bool.toString (O.isContinuation h)
               ^ "\n")
      end)
    allPages

val () = print "\nCRC check (each page's stored CRC recomputed and compared):\n"
val () =
  List.app
    (fn pg => print ("  checkCrc = " ^ Bool.toString (O.checkCrc pg) ^ "\n"))
    allPages

val serial1001Pages = O.pagesForSerial stream 0w1001
val () = print ("\nPages for serial 1001: count = "
                ^ Int.toString (List.length serial1001Pages) ^ "\n")

val () = print "\nPackets reassembled from serial 1001 (two short packets, no continuation):\n"
val () =
  List.app
    (fn pkt => print ("  \"" ^ vecToAscii pkt
                     ^ "\" (" ^ Int.toString (Word8Vector.length pkt) ^ " bytes)\n"))
    (O.packets serial1001Pages)

val serial2002Pages = O.pagesForSerial stream 0w2002
val () = print "\nPackets reassembled from serial 2002 (one packet spanning two pages via a 255-byte lacing continuation):\n"
val () =
  List.app
    (fn pkt => print ("  " ^ Int.toString (Word8Vector.length pkt) ^ " bytes\n"))
    (O.packets serial2002Pages)
