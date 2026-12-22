-----------------------------------------------------------------------
--  util-encoders-mlkem-tests - ML-KEM function tests
--  Copyright (C) 2026 Stephane Carrez
--  Written by Stephane Carrez (Stephane.Carrez@gmail.com)
--  SPDX-License-Identifier: Apache-2.0
-----------------------------------------------------------------------

with Util.Tests;
package Util.Encoders.MLKEM.Tests is

   procedure Add_Tests (Suite : in Util.Tests.Access_Test_Suite);

   type Test is new Util.Tests.Test with null record;

   --  Test the public key, private key, ciphertext and shared secret sizes.
   procedure Test_Sizes (T : in out Test);

   --  Test the KeyGen known-answer vector (CCTC ML-KEM-768 intermediate vector).
   procedure Test_KeyGen_KAT (T : in out Test);

   --  Test the deterministic Encaps known-answer vector.
   procedure Test_Encaps_KAT (T : in out Test);

   --  Test the Decaps known-answer vector.
   procedure Test_Decaps_KAT (T : in out Test);

   --  Test invalid ciphertext handling (length check and implicit rejection).
   procedure Test_Reject (T : in out Test);

   --  Test key generation from a random generator and an encaps/decaps roundtrip.
   procedure Test_Random_Roundtrip (T : in out Test);

end Util.Encoders.MLKEM.Tests;
