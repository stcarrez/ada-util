-----------------------------------------------------------------------
--  util-encoders-der-tests - DER encoding/decoding tests
--  Copyright (C) 2026 Stephane Carrez
--  Written by Stephane Carrez (Stephane.Carrez@gmail.com)
--  SPDX-License-Identifier: Apache-2.0
-----------------------------------------------------------------------

with Util.Test_Caller;

package body Util.Encoders.DER.Tests is

   package Caller is new Util.Test_Caller (Test, "Encoders.DER");

   Hex_Dec : constant Util.Encoders.Decoder := Util.Encoders.Create ("hex");
   Hex_Enc : constant Util.Encoders.Encoder := Util.Encoders.Create ("hex");

   --  A PKCS#8 PrivateKeyInfo with an Ed25519 key (from
   --  'openssl genpkey -algorithm ed25519 -outform DER'):
   --  SEQUENCE { INTEGER 0, SEQUENCE { OID 1.3.101.112 },
   --             OCTET STRING { OCTET STRING { 32-byte seed } } }
   PKCS8_DER : constant String :=
     ("302e020100300506032b657004220420b7a583a7fcf9c9ef225ec4eb1be8ec788c95a5"
      & "b4e25db0942a46c7ace94dcf41");

   Ed25519_OID : constant Stream_Element_Array := [16#2B#, 16#65#, 16#70#];

   procedure Add_Tests (Suite : in Util.Tests.Access_Test_Suite) is
   begin
      Caller.Add_Test (Suite, "Test Util.Encoders.DER.Decode",
                       Test_Decode'Access);
      Caller.Add_Test (Suite, "Test Util.Encoders.DER.Encode",
                       Test_Encode'Access);
      Caller.Add_Test (Suite, "Test Util.Encoders.DER.Decode_Error",
                       Test_Decode_Error'Access);
   end Add_Tests;

   --  ------------------------------
   --  Parse the PKCS#8 structure with the DER reader.
   --  ------------------------------
   procedure Test_Decode (T : in out Test) is
      Data : constant Stream_Element_Array := Hex_Dec.Decode_Binary (PKCS8_DER);
      Pos  : Stream_Element_Offset := Data'First;
      Tag  : Tag_Type;
      Len  : Stream_Element_Offset;
   begin
      DER.Get_Header (Data, Pos, Tag, Len);
      T.Assert (Tag = TAG_SEQUENCE and Len = Data'Length - 2, "Invalid outer SEQUENCE");

      declare
         V : constant Stream_Element_Array := DER.Get_Integer (Data, Pos);
      begin
         T.Assert (V'Length = 1 and then V (V'First) = 0, "Invalid version INTEGER");
      end;

      DER.Get_Header (Data, Pos, Tag, Len);  --  AlgorithmIdentifier SEQUENCE
      T.Assert (Tag = TAG_SEQUENCE, "Invalid AlgorithmIdentifier");
      declare
         Alg_End : constant Stream_Element_Offset := Pos + Len - 1;
         Oid     : constant Stream_Element_Array := DER.Get_OID (Data, Pos);
      begin
         T.Assert (Oid = Ed25519_OID, "Invalid algorithm OID");
         T.Assert (Pos > Alg_End, "AlgorithmIdentifier should have no parameters");
      end;

      DER.Get_Header (Data, Pos, Tag, Len);  --  privateKey OCTET STRING
      T.Assert (Tag = TAG_OCTET_STRING, "Invalid privateKey OCTET STRING");
      declare
         P    : Stream_Element_Offset := Pos;
         T2   : Tag_Type;
         L2   : Stream_Element_Offset;
         Seed : Stream_Element_Array (1 .. 32);
      begin
         DER.Get_Header (Data, P, T2, L2);  --  nested OCTET STRING
         T.Assert (T2 = TAG_OCTET_STRING and L2 = 32, "Invalid seed OCTET STRING");
         Seed := DER.Get_Content (Data, P, L2);
         T.Assert (Hex_Enc.Encode_Binary (Seed)
                   = "B7A583A7FCF9C9EF225EC4EB1BE8EC788C95A5B4E25DB0942A46C7ACE94DCF41",
                   "Invalid seed");
      end;
   end Test_Decode;

   --  ------------------------------
   --  Encode elements and read them back.
   --  ------------------------------
   procedure Test_Encode (T : in out Test) is
   begin
      --  Length encoding: short and long forms.
      T.Assert (DER.Encode_Length (5) = [1 => 16#05#], "Invalid short length");
      T.Assert (DER.Encode_Length (200) = [16#81#, 16#C8#], "Invalid long length (1 byte)");
      T.Assert (DER.Encode_Length (1000) = [16#82#, 16#03#, 16#E8#],
                "Invalid long length (2 bytes)");

      --  INTEGER: a leading 0x00 is added when the high bit is set.
      T.Assert (DER.Encode_Integer ([16#01#]) = [16#02#, 16#01#, 16#01#],
                "Invalid INTEGER 1");
      T.Assert (DER.Encode_Integer ([16#80#]) = [16#02#, 16#02#, 16#00#, 16#80#],
                "Invalid INTEGER with high bit set");
      T.Assert (DER.Encode_Integer ([16#00#, 16#00#, 16#2A#]) = [16#02#, 16#01#, 16#2A#],
                "Invalid INTEGER with leading zeros");

      --  OID encoding.
      T.Assert (DER.Encode_OID ("1.3.101.112") = [16#06#, 16#03#, 16#2B#, 16#65#, 16#70#],
                "Invalid Ed25519 OID");
      T.Assert (DER.Encode_OID ("1.2.840.113549.1.1.1")
                = [16#06#, 16#09#, 16#2A#, 16#86#, 16#48#, 16#86#, 16#F7#, 16#0D#,
                   16#01#, 16#01#, 16#01#],
                "Invalid rsaEncryption OID");

      --  An ECDSA-style signature: SEQUENCE { INTEGER r, INTEGER s } read back.
      declare
         R   : constant Stream_Element_Array (1 .. 32) := [others => 16#11#];
         S   : constant Stream_Element_Array (1 .. 32) := [others => 16#80#];
         Sig : constant Stream_Element_Array
           := DER.Encode_Sequence (DER.Encode_Integer (R) & DER.Encode_Integer (S));
         Pos : Stream_Element_Offset := Sig'First;
         Tag : Tag_Type;
         Len : Stream_Element_Offset;
      begin
         DER.Get_Header (Sig, Pos, Tag, Len);
         T.Assert (Tag = TAG_SEQUENCE, "Signature is not a SEQUENCE");
         declare
            R2 : constant Stream_Element_Array := DER.Get_Integer (Sig, Pos);
            S2 : constant Stream_Element_Array := DER.Get_Integer (Sig, Pos);
         begin
            T.Assert (R2 = R, "Invalid r roundtrip");
            --  The INTEGER content keeps the 0x00 sign byte added on encoding.
            T.Assert (S2 = ([1 => 0] & S), "Invalid s roundtrip (high bit)");
            T.Assert (Pos = Sig'Last + 1, "Trailing data in signature");
         end;
      end;

      --  OCTET STRING and BIT STRING.
      T.Assert (DER.Encode_Octet_String ([16#AA#, 16#BB#]) = [16#04#, 16#02#, 16#AA#, 16#BB#],
                "Invalid OCTET STRING");
      T.Assert (DER.Encode_Bit_String ([16#AB#, 16#CD#]) = [16#03#, 16#03#, 16#00#,
                16#AB#, 16#CD#],
                "Invalid BIT STRING");
   end Test_Encode;

   --  ------------------------------
   --  Malformed input must raise Encoding_Error.
   --  ------------------------------
   procedure Test_Decode_Error (T : in out Test) is
      Data : constant Stream_Element_Array := Hex_Dec.Decode_Binary (PKCS8_DER);
   begin
      --  Truncated content.
      declare
         Bad : constant Stream_Element_Array := Data (Data'First .. Data'Last - 5);
         Pos : Stream_Element_Offset := Bad'First;
         Tag : Tag_Type;
         Len : Stream_Element_Offset;
      begin
         DER.Get_Header (Bad, Pos, Tag, Len);
         Util.Tests.Fail (T, "No Encoding_Error for truncated DER");
      exception
         when Encoding_Error =>
            null;
      end;

      --  Get_Integer on a SEQUENCE must be rejected.
      declare
         Pos : Stream_Element_Offset := Data'First;
         V   : Stream_Element_Array (1 .. 1) with Unreferenced;
      begin
         V := DER.Get_Integer (Data, Pos);
         Util.Tests.Fail (T, "No Encoding_Error for Get_Integer on a SEQUENCE");
      exception
         when Encoding_Error =>
            null;
      end;

      --  Invalid OID string must be rejected.
      declare
         O : Stream_Element_Array (1 .. 1) with Unreferenced;
      begin
         O := DER.Encode_OID ("not-an-oid");
         Util.Tests.Fail (T, "No Encoding_Error for an invalid OID string");
      exception
         when Encoding_Error =>
            null;
      end;
   end Test_Decode_Error;

end Util.Encoders.DER.Tests;
