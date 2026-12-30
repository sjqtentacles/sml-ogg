structure Ogg :> OGG =
struct
  type page = { header : Word8Vector.vector, body : Word8Vector.vector }

  type header =
    { version    : int
    , headerType : Word8.word
    , granulePos : LargeInt.int
    , serialNo   : Word32.word
    , seqNo      : Word32.word
    , crc        : Word32.word
    , lacing     : int list }

  val capturePattern = Word8Vector.fromList [0wx4F, 0wx67, 0wx67, 0wx53]

  fun take n v off =
    Word8Vector.tabulate (n, fn i => Word8Vector.sub (v, off + i))

  fun findPage v off =
    if off + 4 > Word8Vector.length v then NONE
    else if Word8Vector.sub (v,off)=0wx4F andalso Word8Vector.sub (v,off+1)=0wx67
         andalso Word8Vector.sub (v,off+2)=0wx67 andalso Word8Vector.sub (v,off+3)=0wx53
    then SOME off else findPage v (off + 1)

  (* The page starting at `off`, or NONE if the input ends before its last
     byte. *)
  fun readPage v off =
    let
      val avail = Word8Vector.length v - off
    in
      if avail < 27 then NONE
      else
        let val segCount = Word8.toInt (Word8Vector.sub (v, off + 26))
            val hdrLen = 27 + segCount
        in
          if avail < hdrLen then NONE
          else
            let
              val segs = List.tabulate (segCount, fn i =>
                           Word8.toInt (Word8Vector.sub (v, off + 27 + i)))
              val bodyLen = List.foldl op+ 0 segs
            in
              if avail < hdrLen + bodyLen then NONE
              else SOME { header = take hdrLen v off
                        , body = take bodyLen v (off + hdrLen) }
            end
        end
    end

  fun pageLen ({header, body} : page) =
    Word8Vector.length header + Word8Vector.length body

  fun segment v =
    let fun loop off acc =
          case findPage v off of
              NONE => List.rev acc
            | SOME p =>
                (case readPage v p of
                     NONE => List.rev acc            (* truncated last page *)
                   | SOME pg => loop (p + pageLen pg) (pg :: acc))
    in loop 0 [] end

  val pages = segment

  (* Little-endian integer readers over a header vector; le64 is signed. *)
  fun le32 h off : Word32.word =
    let fun b i = Word32.fromInt (Word8.toInt (Word8Vector.sub (h, off + i)))
    in Word32.orb (b 0,
        Word32.orb (Word32.<< (b 1, 0w8),
         Word32.orb (Word32.<< (b 2, 0w16), Word32.<< (b 3, 0w24)))) end

  fun le64 h off : LargeInt.int =
    let fun b i = LargeInt.fromInt (Word8.toInt (Word8Vector.sub (h, off + i)))
        fun pow256 0 = (1 : LargeInt.int) | pow256 i = 256 * pow256 (i - 1)
        val terms = List.tabulate (8, fn i => b i * pow256 i)
        val u = List.foldl (op +) 0 terms
    in if Word8Vector.sub (h, off + 7) >= 0wx80 then u - pow256 8 else u end

  fun parseHeader ({header=h, ...} : page) : header =
    let val segCount = Word8.toInt (Word8Vector.sub (h, 26))
        val lacing = List.tabulate (segCount, fn i => Word8.toInt (Word8Vector.sub (h, 27 + i)))
    in { version    = Word8.toInt (Word8Vector.sub (h, 4))
       , headerType = Word8Vector.sub (h, 5)
       , granulePos = le64 h 6
       , serialNo   = le32 h 14
       , seqNo      = le32 h 18
       , crc        = le32 h 22
       , lacing     = lacing } end

  fun isContinuation  (hd : header) = Word8.andb (#headerType hd, 0wx01) <> 0w0
  fun isBeginOfStream (hd : header) = Word8.andb (#headerType hd, 0wx02) <> 0w0
  fun isEndOfStream   (hd : header) = Word8.andb (#headerType hd, 0wx04) <> 0w0

  fun pagesForSerial v serial =
    List.filter (fn pg => #serialNo (parseHeader pg) = serial) (segment v)

  (* Packet reassembly. Walk pages in order; within each page split the body by
     the lacing table: accumulate segment bytes, and whenever a lacing value is
     < 255 close the current packet. A 255 lacing continues into the next
     segment, and into the next page of the same logical stream. *)
  fun packets pgs =
    let
      fun concatRev chunks =
        Word8Vector.concat (List.rev chunks)

      (* One entry per serial number seen, in order of first appearance: the
         sequence number expected next, and the reversed chunks of the packet
         left open by the stream's last page ([] if none). *)
      fun lookup (serial, []) = NONE
        | lookup (serial, (s, next, cur) :: rest) =
            if s = serial then SOME (next, cur) else lookup (serial, rest)
      fun store (e, []) = [e]
        | store (e as (serial, _, _), (x as (s, _, _)) :: rest) =
            if s = serial then e :: rest else x :: store (e, rest)

      fun overPage (pg, (streams, acc)) =
        let
          val hd = parseHeader pg
          val body = #body pg
          val serial = #serialNo hd
          (* the open packet, if this page really carries it on; a page with no
             segments holds no packet data, so it does not end the packet *)
          val pending =
            case lookup (serial, streams) of
                NONE => []
              | SOME (next, cur) =>
                  if #seqNo hd = next
                     andalso (isContinuation hd orelse null (#lacing hd))
                  then cur else []

          (* skip the rest of a packet whose beginning is missing *)
          fun orphan ([], off) = ([], off)
            | orphan (lace :: rest, off) =
                if lace < 255 then (rest, off + lace) else orphan (rest, off + lace)

          fun go ([], _, cur, acc) = (cur, acc)
            | go (lace :: rest, off, cur, acc) =
                let val chunk = take lace body off
                    val cur' = chunk :: cur
                    val off' = off + lace
                in if lace < 255
                   then go (rest, off', [], (concatRev cur' :: acc))  (* packet ends *)
                   else go (rest, off', cur', acc)                    (* continues *)
                end

          val (laces, off) =
            if isContinuation hd andalso null pending
            then orphan (#lacing hd, 0)
            else (#lacing hd, 0)
          val (cur, acc) = go (laces, off, pending, acc)
        in (store ((serial, #seqNo hd + 0w1, cur), streams), acc) end

      val (streams, acc) = List.foldl overPage ([], []) pgs
      (* incomplete tails *)
      val tails = List.mapPartial
        (fn (_, _, cur) => if null cur then NONE else SOME (concatRev cur)) streams
    in List.revAppend (acc, tails) end

  (* Ogg CRC-32: poly 0x04C11DB7, init 0, no input/output reflection, no final
     XOR. Computed MSB-first. *)
  val crcTable : Word32.word vector =
    Vector.tabulate (256, fn n =>
      let
        val r0 = Word32.<< (Word32.fromInt n, 0w24)
        fun step (r : Word32.word) =
          if Word32.andb (r, 0wx80000000) <> 0w0
          then Word32.xorb (Word32.<< (r, 0w1), 0wx04c11db7)
          else Word32.<< (r, 0w1)
        fun iter (0, r) = r | iter (k, r) = iter (k - 1, step r)
      in iter (8, r0) end)

  fun crc v =
    let
      val n = Word8Vector.length v
      fun loop (i, r) =
        if i >= n then r
        else
          let val byte = Word32.fromInt (Word8.toInt (Word8Vector.sub (v, i)))
              val idx = Word32.andb (Word32.xorb (Word32.>> (r, 0w24), byte), 0wxFF)
              val tbl = Vector.sub (crcTable, Word32.toInt idx)
          in loop (i + 1, Word32.xorb (Word32.<< (r, 0w8), tbl)) end
    in loop (0, 0w0) end

  fun checkCrc (pg as {header=h, body} : page) =
    let
      val hd = parseHeader pg
      val hlen = Word8Vector.length h
      (* full page bytes with the 4 CRC bytes (offset 22..25) zeroed *)
      val full = Word8Vector.concat [h, body]
      val zeroed = Word8Vector.tabulate (Word8Vector.length full,
                     fn i => if i >= 22 andalso i < 26 then 0w0 else Word8Vector.sub (full, i))
    in crc zeroed = #crc hd end

  fun scan v =
    let
      val n = Word8Vector.length v
      fun skip (from, upto, acc) =
        if upto > from then (from, upto - from) :: acc else acc
      (* `from` is the end of the last accepted page *)
      fun loop (off, from, pgs, skipped) =
        case findPage v off of
            NONE => { pages = List.rev pgs, skipped = List.rev (skip (from, n, skipped)) }
          | SOME p =>
              let
                val found =
                  if p + 4 < n andalso Word8Vector.sub (v, p + 4) = 0w0
                  then readPage v p else NONE
              in
                case found of
                    SOME pg =>
                      if checkCrc pg
                      then let val next = p + pageLen pg
                           in loop (next, next, (p, pg) :: pgs, skip (from, p, skipped)) end
                      else loop (p + 1, from, pgs, skipped)
                  | NONE => loop (p + 1, from, pgs, skipped)
              end
    in loop (0, 0, [], []) end
end
