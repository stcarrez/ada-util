-----------------------------------------------------------------------
--  util-encoders-ed25519-tests - Ed25519 function tests
--  Copyright (C) 2026 Stephane Carrez
--  Written by Stephane Carrez (Stephane.Carrez@gmail.com)
--  SPDX-License-Identifier: Apache-2.0
-----------------------------------------------------------------------
with Util.Test_Caller;
with Util.Encoders.Random.Pseudo;
with Util.Encoders.Random.System;
with Util.Encoders.Limbs.Tests;

package body Util.Encoders.Ed25519.Tests is

   package Caller is new Util.Test_Caller (Test, "Encoders.Ed25519");

   Hex_Dec : constant Util.Encoders.Decoder := Util.Encoders.Create ("hex");
   Hex_Enc : constant Util.Encoders.Encoder := Util.Encoders.Create ("hex");

   --  DER of a PKCS#8 PrivateKeyInfo with an Ed25519 key (PEM PRIVATE KEY,
   --  from 'openssl genpkey -algorithm ed25519').
   DER_Priv : constant String :=
     ("302e020100300506032b657004220420b7a583a7fcf9c9ef225ec4eb1be8ec78"
      & "8c95a5b4e25db0942a46c7ace94dcf41");

   --  DER of the X.509 SubjectPublicKeyInfo of the same Ed25519 key (PEM PUBLIC KEY).
   DER_Pub : constant String :=
     ("302a300506032b65700321000d3ed9aeba736fd4fe1ceee2cd0e389f9be5599d"
      & "99b73fe20820bcbcd6a90ded");

   --  Reference signature of MSG made by 'openssl pkeyutl -sign -rawin'.
   DER_Sig : constant String :=
     ("302D7C85658468E1BBB7D3A445417F8733A2C27E7D16A4838703D2899CF51EB9"
      & "290DDEC07BD8D18CDFC86DC52C07C3DF8D4FEA753F8D11A2C2364FE587A7F506");
   --  The raw 32-byte seed of the same Ed25519 key.
   Seed : constant String := ("b7a583a7fcf9c9ef225ec4eb1be8ec788c95a5b4e25db0942a46c7ace94dcf41");

   procedure Add_Tests (Suite : in Util.Tests.Access_Test_Suite) is
   begin
      Caller.Add_Test (Suite, "Test Util.Encoders.Ed25519.Create_Private_Key",
                       Test_Create_Private_Key'Access);
      Caller.Add_Test (Suite, "Test Util.Encoders.Ed25519.Load_DER",
                       Test_Load_DER'Access);
      Util.Encoders.Limbs.Tests.Add_Tests (Suite);
   end Add_Tests;

   --  ------------------------------
   --  Test the creation of a random Ed25519 private key.
   --  ------------------------------
   procedure Test_Create_Private_Key (T : in out Test) is
      Msg   : constant Stream_Element_Array := Hex_Dec.Decode_Binary ("48656c6c6f");  --  "Hello"
      Seed1 : Private_Key;
      Seed2 : Private_Key;
      All_Zero : Boolean;
      Rand  : Util.Encoders.Random.Pseudo.Pseudo_Generator;
   begin
      Create_Private_Key (Rand, Seed1);
      Create_Private_Key (Rand, Seed2);
      T.Assert (Seed1.Secret /= Seed2.Secret, "Two created private keys are identical");
      All_Zero := True;
      for B of Seed1.Secret loop
         if B /= 0 then
            All_Zero := False;
         end if;
      end loop;
      T.Assert (not All_Zero, "Created private key is all zeros");

      --  The created key can be used to sign and verify.
      declare
         Pub : constant Public_Key := Get_Public_Key (Seed1);
      begin
         T.Assert (Verify (Pub, Msg, Sign (Seed1, Msg)),
                   "Signature with a created key not verified");
      end;

      --  The generator can be provided explicitly.
      declare
         Sys : Util.Encoders.Random.System.System_Generator;
         S3  : Private_Key;
         S4  : Private_Key;
      begin
         Create_Private_Key (Sys, S3);
         Create_Private_Key (Rand, S4);
         T.Assert (S3.Secret /= Seed1.Secret
                   and then S4.Secret /= Seed1.Secret
                   and then S3.Secret /= S4.Secret,
                   "Created private keys are not independent");
      end;
   end Test_Create_Private_Key;

   --  ------------------------------
   --  Test loading Ed25519 keys from their DER encoding (PKCS#8 / SPKI forms
   --  produced by openssl) and from the raw 32-byte key.
   --  ------------------------------
   procedure Test_Load_DER (T : in out Test) is
      Msg : constant Stream_Element_Array := Hex_Dec.Decode_Binary ("48656c6c6f");  --  "Hello"
      Sig : constant Stream_Element_Array := Hex_Dec.Decode_Binary (DER_Sig);
   begin
      --  Load the private key from the PKCS#8 DER and sign: Ed25519 is
      --  deterministic so the signature must match the openssl reference.
      declare
         Priv : constant Private_Key := Load_Private_Key (Hex_Dec.Decode_Binary (DER_Priv));
      begin
         T.Assert (Hex_Enc.Encode_Binary (Sign (Priv, Msg)) = DER_Sig,
                   "Invalid signature with the PKCS#8 DER private key");
      end;

      --  Loading the raw 32-byte seed must give the same key.
      declare
         Priv  : constant Private_Key := Load_Private_Key (Hex_Dec.Decode_Binary (Seed));
         Priv2 : constant Private_Key := Load_Private_Key (Hex_Dec.Decode_Binary (DER_Priv));
      begin
         T.Assert (Priv.Secret = Priv2.Secret, "Raw seed and PKCS#8 DER keys differ");
         T.Assert (Get_Public_Key (Priv) = Get_Public_Key (Priv2),
                   "Raw seed and PKCS#8 DER public keys differ");
      end;

      --  Load the public key from the SPKI DER and verify the reference signature.
      declare
         Pub : constant Public_Key := Load_Public_Key (Hex_Dec.Decode_Binary (DER_Pub));
      begin
         T.Assert (Verify (Pub, Msg, Sig), "SPKI DER public key does not verify the signature");
      end;

      --  Loading the raw 32-byte public key must give the same key.
      declare
         Pub_Der : constant Public_Key := Load_Public_Key (Hex_Dec.Decode_Binary (DER_Pub));
         Pub     : constant Public_Key := Load_Public_Key (Pub_Der);
      begin
         T.Assert (Pub = Pub_Der, "Raw public key and SPKI DER public key differ");
         T.Assert (Verify (Pub, Msg, Sig), "Raw public key does not verify the signature");
      end;

      --  A SPKI with a wrong algorithm OID must be rejected.
      declare
         Wrong_OID : constant Stream_Element_Array :=
           [16#30#, 16#0A#,                          --  SEQUENCE len 10
            16#30#, 16#05#,                          --  AlgorithmIdentifier SEQUENCE len 5
            16#06#, 16#03#, 16#2B#, 16#65#, 16#71#,  --  OID 1.3.101.113 (not Ed25519)
            16#03#, 16#01#, 16#00#];                 --  BIT STRING len 1, content 00
      begin
         declare
            Pub : constant Public_Key := Load_Public_Key (Wrong_OID);
         begin
            if Pub'Length > 0 then
               Util.Tests.Fail (T, "No Encoding_Error raised for a non-Ed25519 OID");
            end if;
         end;
      exception
         when Encoding_Error =>
            null;
      end;

      --  Truncated DER must be rejected.
      declare
         procedure Try_Truncated;
         D   : constant Stream_Element_Array := Hex_Dec.Decode_Binary (DER_Priv);
         Bad : constant Stream_Element_Array := D (D'First .. D'Last - 3);

         procedure Try_Truncated is
            Priv : constant Private_Key := Load_Private_Key (Bad);
         begin
            if Priv.Secret'Length = 0 then
               Util.Tests.Fail (T, "No Encoding_Error raised for truncated DER");
            end if;
         end Try_Truncated;
      begin
         Try_Truncated;
      exception
         when Encoding_Error =>
            null;
      end;
   end Test_Load_DER;

end Util.Encoders.Ed25519.Tests;
