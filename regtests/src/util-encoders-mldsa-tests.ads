-----------------------------------------------------------------------
--  util-encoders-mldsa-tests - ML-DSA function tests
--  Copyright (C) 2026 Stephane Carrez
--  Written by Stephane Carrez (Stephane.Carrez@gmail.com)
--  SPDX-License-Identifier: Apache-2.0
-----------------------------------------------------------------------

with Util.Tests;
package Util.Encoders.MLDSA.Tests is

   procedure Add_Tests (Suite : in Util.Tests.Access_Test_Suite);

   type Test is new Util.Tests.Test with null record;

   --  Test the public key, private key and signature sizes of the parameter sets.
   procedure Test_Sizes (T : in out Test);

   --  Test the KeyGen known-answer vector (FIPS 204 / wycheproof ML-DSA-44).
   procedure Test_KeyGen_KAT (T : in out Test);

   --  Test the deterministic Sign known-answer vector.
   procedure Test_Sign_KAT (T : in out Test);

   --  Test that the known-answer signature verifies.
   procedure Test_Verify_KAT (T : in out Test);

   --  Test that invalid signatures, messages and keys are rejected.
   procedure Test_Verify_Reject (T : in out Test);

   --  Test the key generation from a random generator and a sign/verify roundtrip.
   procedure Test_Random_Roundtrip (T : in out Test);

end Util.Encoders.MLDSA.Tests;
