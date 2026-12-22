-----------------------------------------------------------------------
--  util-encoders-der -- DER (ASN.1) decoding and encoding (RFC 5280, X.690)
--  Copyright (C) 2026 Stephane Carrez
--  Written by Stephane Carrez (Stephane.Carrez@gmail.com)
--  SPDX-License-Identifier: Apache-2.0
-----------------------------------------------------------------------

with Ada.Streams;

--  == DER (ASN.1) decoding and encoding ==
--  The `Util.Encoders.DER` package provides a minimal DER (Distinguished Encoding
--  Rules, X.690) reader and writer used to parse and produce the ASN.1 structures
--  that carry public and private keys (X.509 SubjectPublicKeyInfo, PKCS#8
--  PrivateKeyInfo, PKCS#1 RSA keys) and signatures (ECDSA `SEQUENCE { r, s }`).
--
--  The reader works on a byte array with a cursor position: `Get_Header` reads a
--  TLV (tag, length, value) header, `Get_Integer`/`Get_OID` read a tagged value,
--  and `Skip_TLV` skips a whole element.  All malformed or truncated input raises
--  **Encoding_Error**.
--
--  The writer is functional: `Encode_TLV` wraps a content with a tag and length,
--  and `Encode_Integer`, `Encode_OID`, `Encode_Sequence`, `Encode_Octet_String` and
--  `Encode_Bit_String` build the common elements.  For example, an ECDSA
--  signature is `Encode_Sequence (Encode_Integer (R) & Encode_Integer (S))`.
package Util.Encoders.DER is

   subtype Tag_Type is Ada.Streams.Stream_Element;

   --  Universal DER tags used by the key and signature formats.
   TAG_INTEGER      : constant Tag_Type := 16#02#;
   TAG_BIT_STRING   : constant Tag_Type := 16#03#;
   TAG_OCTET_STRING : constant Tag_Type := 16#04#;
   TAG_NULL         : constant Tag_Type := 16#05#;
   TAG_OID          : constant Tag_Type := 16#06#;
   TAG_SEQUENCE     : constant Tag_Type := 16#30#;

   --  ====================== Reader ======================

   --  Read a DER TLV header at **Pos**: on return **Tag** and **Len**
   --  hold the tag and the content length, and **Pos** points to the first
   --  content byte.  Raises **Encoding_Error** on truncated or invalid data.
   procedure Get_Header (Data : in Ada.Streams.Stream_Element_Array;
                         Pos  : in out Ada.Streams.Stream_Element_Offset;
                         Tag  : out Tag_Type;
                         Len  : out Ada.Streams.Stream_Element_Offset);

   --  Return the tag of the TLV at **Pos** without moving **Pos**.
   function Peek_Tag (Data : in Ada.Streams.Stream_Element_Array;
                      Pos  : in Ada.Streams.Stream_Element_Offset) return Tag_Type;

   --  Return the content of the TLV whose header was read at **Pos** with
   --  length **Len**.
   function Get_Content (Data : in Ada.Streams.Stream_Element_Array;
                         Pos  : in Ada.Streams.Stream_Element_Offset;
                         Len  : in Ada.Streams.Stream_Element_Offset)
                         return Ada.Streams.Stream_Element_Array;

   --  Check that **Tag** is **Expected**, raise **Encoding_Error** with
   --  **Message** otherwise.
   procedure Check_Tag (Tag      : in Tag_Type;
                        Expected : in Tag_Type;
                        Message  : in String);

   --  Read a DER INTEGER at **Pos** and return its content as a big-endian
   --  byte array.  **Pos** is moved past the INTEGER.
   --  Raises **Encoding_Error** if the element is not an INTEGER.
   function Get_Integer (Data : in Ada.Streams.Stream_Element_Array;
                         Pos  : in out Ada.Streams.Stream_Element_Offset)
                         return Ada.Streams.Stream_Element_Array;

   --  Read a DER OID at **Pos** and return its content bytes (the base-128
   --  encoding of the arcs).  **Pos** is moved past the OID.
   --  Raises **Encoding_Error** if the element is not an OID.
   function Get_OID (Data : in Ada.Streams.Stream_Element_Array;
                     Pos  : in out Ada.Streams.Stream_Element_Offset)
                     return Ada.Streams.Stream_Element_Array;

   --  Skip the whole TLV at **Pos**.
   procedure Skip_TLV (Data : in Ada.Streams.Stream_Element_Array;
                       Pos  : in out Ada.Streams.Stream_Element_Offset);

   --  ====================== Writer ======================

   --  Encode a DER length (short form below 128, long form otherwise).
   function Encode_Length (Len : in Ada.Streams.Stream_Element_Offset)
                           return Ada.Streams.Stream_Element_Array;

   --  Encode a TLV: the tag, the encoded length and the content.
   function Encode_TLV (Tag     : in Tag_Type;
                        Content : in Ada.Streams.Stream_Element_Array)
                        return Ada.Streams.Stream_Element_Array;

   --  Encode a SEQUENCE wrapping the content.
   function Encode_Sequence (Content : in Ada.Streams.Stream_Element_Array)
                              return Ada.Streams.Stream_Element_Array;

   --  Encode a big-endian byte array as a DER INTEGER: leading zero bytes are
   --  removed and a 0x00 byte is prepended when the high bit of the first byte
   --  is set so that the value is positive.
   function Encode_Integer (Value : in Ada.Streams.Stream_Element_Array)
                             return Ada.Streams.Stream_Element_Array;

   --  Encode a dotted-decimal OID string (e.g. "1.3.101.112") as a DER OID TLV.
   --  Raises **Encoding_Error** if the string is not a valid OID.
   function Encode_OID (OID : in String) return Ada.Streams.Stream_Element_Array;

   --  Encode the content as a DER OCTET STRING.
   function Encode_Octet_String (Content : in Ada.Streams.Stream_Element_Array)
                                return Ada.Streams.Stream_Element_Array;

   --  Encode the content as a DER BIT STRING with **Unused_Bits** unused
   --  bits in the last byte (0 by default).
   function Encode_Bit_String (Content    : in Ada.Streams.Stream_Element_Array;
                                Unused_Bits : in Natural := 0)
                                return Ada.Streams.Stream_Element_Array;

end Util.Encoders.DER;
