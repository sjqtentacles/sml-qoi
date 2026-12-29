(* test_reference.sml -- cross-check against the OFFICIAL QOI reference encoder.

   test/fixtures/reference.qoi was produced by the canonical phoboslab/qoi
   `qoi_encode` (see tools/genqoi.c) from a 32x32 image whose pixels are mirrored
   by Support.referenceImage. We assert:

     (1) Qoi.decode of the committed fixture reproduces that image exactly
         (an independent third-party encoder -> our decoder), and
     (2) Qoi.encode of that image reproduces the fixture byte-for-byte
         (our encoder -> identical to the reference encoder).

   Together these pin our codec to the spec, not just to itself. *)

structure ReferenceTests =
struct
  open Support
  open Harness

  val fixturePath = "test/fixtures/reference.qoi"

  fun run () =
    let
      val () = section "QOI reference fixture (official qoi_encode)"
      val refBytes = readFile fixturePath
      val img = referenceImage ()

      val () = check "fixture header is valid qoif/32x32/RGBA"
                 (header refBytes = expectedHeader (32, 32))
      val () = check "fixture ends with the 8-byte end marker"
                 (endMarker refBytes = theEndMarker)

      (* (1) reference encoder -> our decoder reproduces the source pixels *)
      val decoded = Q.decode refBytes
      val () = checkInt "decoded width"  (32, #width decoded)
      val () = checkInt "decoded height" (32, #height decoded)
      val () = check "decode(reference.qoi) = source image" (sameImage (decoded, img))

      (* (2) our encoder -> byte-identical to the reference encoder *)
      val () = check "encode(image) = reference.qoi (byte-exact)"
                 (Q.encode img = refBytes)
      val () = checkInt "encoded length matches fixture"
                 (Word8Vector.length refBytes, Word8Vector.length (Q.encode img))

      val () = section "QOI malformed input"
      val () = checkRaises "empty input" (fn () => Q.decode (Word8Vector.fromList []))
      val () = checkRaises "bad magic"
                 (fn () => Q.decode (fromInts [0,1,2,3, 0,0,0,1, 0,0,0,1, 4,0, 0,0,0,0,0,0,0,1]))
      val () = checkRaises "truncated header"
                 (fn () => Q.decode (fromInts [0x71,0x6F,0x69,0x66, 0,0,0,1]))

      (* `rejects` accepts only the documented exception *)
      fun rejects name f =
        check name ((ignore (f () : I.image); false) handle Q.Qoi _ => true | _ => false)
      fun stream (dims, tail, chunks, marker) =
        fromInts (qoifMagic @ dims @ tail @ chunks @ marker)
      val one = [0,0,0,1, 0,0,0,1]
      fun px (channels, chunks) = stream (one, [channels, 0], chunks, theEndMarker)
      fun decodesTo name (expected, img : I.image) =
        checkIntList name (expected, toList (#data img))
      fun cut k = Word8VectorSlice.vector (Word8VectorSlice.slice (refBytes, 0, SOME k))

      val () = section "QOI dimension limits"
      val () = rejects "decode: width 2^31"
                 (fn () => Q.decode (stream ([128,0,0,0, 0,0,0,1], [4,0], [], theEndMarker)))
      val () = rejects "decodeLenient: height 2^32-1"
                 (fn () => Q.decodeLenient
                    (stream ([0,0,0,1, 255,255,255,255], [4,0], [], theEndMarker)))
      val () = rejects "decode: 65536x65536"
                 (fn () => Q.decode (stream ([0,1,0,0, 0,1,0,0], [4,0], [], theEndMarker)))
      val () = rejects "decodeLenient: 23170x23170 exceeds maxPixels"
                 (fn () => Q.decodeLenient
                    (stream ([0,0,0x5A,0x82, 0,0,0x5A,0x82], [4,0], [], theEndMarker)))
      val () = checkInt "maxPixels" (400000000, Q.maxPixels)
      val () = rejects "decodeWith: one pixel over the limit"
                 (fn () => Q.decodeWith { maxPixels = 1023 } refBytes)
      val () = check "decodeWith: exactly at the limit"
                 (sameImage (Q.decodeWith { maxPixels = 1024 } refBytes, img))
      fun encodes (w, h) () =
        (ignore (Q.encode { width = w, height = h, data = fromInts [] }); img)
      val () = rejects "encode: 65536x65536 without data" (encodes (65536, 65536))
      val () = rejects "encode: 0x0" (encodes (0, 0))
      val () = rejects "encode: 0x5" (encodes (0, 5))
      val () = rejects "encode: negative width" (encodes (~1, 1))

      val () = section "QOI truncated and damaged streams"
      val () = rejects "no chunks at all" (fn () => Q.decode (px (4, [])))
      val () = rejects "fixture cut to 100 bytes" (fn () => Q.decode (cut 100))
      val () = rejects "fixture without its last byte"
                 (fn () => Q.decode (cut (Word8Vector.length refBytes - 1)))
      val () = rejects "chunk runs into the end marker" (fn () => Q.decode (px (4, [0xFE,1])))
      val () = rejects "colorspace 77"
                 (fn () => Q.decode (stream (one, [4,77], [0xFE,1,2,3], theEndMarker)))
      val () = decodesTo "colorspace 1 is accepted"
                 ([1,2,3,255], Q.decode (stream (one, [4,1], [0xFE,1,2,3], theEndMarker)))
      val () = rejects "wrong end marker"
                 (fn () => Q.decode (stream (one, [4,0], [0xFE,1,2,3], [5,5,5,5,5,5,5,5])))
      val () = rejects "0x0"
                 (fn () => Q.decode (stream ([0,0,0,0, 0,0,0,0], [4,0], [], theEndMarker)))
      val () = rejects "chunk after the last pixel"
                 (fn () => Q.decode (px (4, [0xFE,1,2,3, 0xC0])))
      val () = rejects "run past the last pixel" (fn () => Q.decode (px (4, [0xC1])))
      val () = decodesTo "run of exactly the remaining pixels"
                 ([0,0,0,255], Q.decode (px (4, [0xC0])))
      val () = decodesTo "decodeLenient: no chunks repeats the initial pixel"
                 ([0,0,0,255], Q.decodeLenient (px (4, [])))
      val () = checkInt "decodeLenient: cut fixture keeps its size"
                 (4096, Word8Vector.length (#data (Q.decodeLenient (cut 100))))
      val () = check "decodeLenient = decode on a valid stream"
                 (sameImage (Q.decodeLenient refBytes, img))

      val () = section "QOI 3-channel streams decode opaque"
      val () = decodesTo "RGBA chunk" ([1,2,3,255], Q.decode (px (3, [0xFF,1,2,3,7])))
      val () = decodesTo "unset index slot" ([0,0,0,255], Q.decode (px (3, [0x00])))
      val () = decodesTo "4-channel stream keeps its alpha"
                 ([1,2,3,7], Q.decode (px (4, [0xFF,1,2,3,7])))
    in
      ()
    end
end
