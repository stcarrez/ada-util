-----------------------------------------------------------------------
--  util-encoders-limbs-tests - Limbs (256-bit limb arithmetic) tests
--  Copyright (C) 2026 Stephane Carrez
--  Written by Stephane Carrez (Stephane.Carrez@gmail.com)
--  SPDX-License-Identifier: Apache-2.0
-----------------------------------------------------------------------

with Util.Tests;
package Util.Encoders.Limbs.Tests is

   procedure Add_Tests (Suite : in Util.Tests.Access_Test_Suite);

   type Test is new Util.Tests.Test with null record;

   --  Test Add/Sub/Ge/Get_Bit with carry and borrow.
   procedure Test_Add_Sub (T : in out Test);

   --  Test Mul_Wide against a reference 256x256 -> 512 product.
   procedure Test_Mul_Wide (T : in out Test);

   --  Test Add_Mod/Sub_Mod with the P-256 prime.
   procedure Test_Mod (T : in out Test);

   --  Test the Montgomery context and multiplication against P-256 references.
   procedure Test_Montgomery (T : in out Test);

   --  Test the big-endian byte conversion roundtrip.
   procedure Test_Bytes (T : in out Test);

end Util.Encoders.Limbs.Tests;
