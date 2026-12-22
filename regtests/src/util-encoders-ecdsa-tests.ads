-----------------------------------------------------------------------
--  util-encoders-ecdsa-tests - ECDSA function tests
--  Copyright (C) 2026 Stephane Carrez
--  Written by Stephane Carrez (Stephane.Carrez@gmail.com)
--  SPDX-License-Identifier: Apache-2.0
-----------------------------------------------------------------------

with Util.Tests;
package Util.Encoders.ECDSA.Tests is

   procedure Add_Tests (Suite : in Util.Tests.Access_Test_Suite);

   type Test is new Util.Tests.Test with null record;

   --  Test the creation of a random ECDSA private key and a sign/verify roundtrip.
   procedure Test_Create_Private_Key (T : in out Test);

   --  Test the RFC 6979 deterministic signature known-answer vector (P-256, SHA-256).
   procedure Test_RFC6979_Vector (T : in out Test);

   --  Test loading ECDSA keys from their DER encoding and openssl reference signature.
   procedure Test_Load_DER (T : in out Test);

end Util.Encoders.ECDSA.Tests;
