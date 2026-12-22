-----------------------------------------------------------------------
--  util-encoders-mlkem-ring-tests - ML-KEM ring arithmetic tests
--  Copyright (C) 2026 Stephane Carrez
--  Written by Stephane Carrez (Stephane.Carrez@gmail.com)
--  SPDX-License-Identifier: Apache-2.0
-----------------------------------------------------------------------

with Util.Tests;
package Util.Encoders.MLKEM.Ring_Tests is

   procedure Add_Tests (Suite : in Util.Tests.Access_Test_Suite);

   type Test is new Util.Tests.Test with null record;

   --  Test the ring constants (N, Q) and the coefficient arithmetic modulo q.
   procedure Test_Constants (T : in out Test);

   --  Test the Montgomery reduction.
   procedure Test_Mont_Reduce (T : in out Test);

   --  Test NTT followed by Inv_NTT is the identity.
   procedure Test_NTT_Roundtrip (T : in out Test);

   --  Test the ring multiplication (NTT-based vs schoolbook negacyclic).
   procedure Test_Mul (T : in out Test);

   --  Test that pointwise multiplication in NTT domain matches ring multiplication.
   procedure Test_Pointwise_Mul (T : in out Test);

end Util.Encoders.MLKEM.Ring_Tests;
