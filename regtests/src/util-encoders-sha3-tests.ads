-----------------------------------------------------------------------
--  util-encoders-sha3-tests - SHA3/SHAKE function tests
--  Copyright (C) 2026 Stephane Carrez
--  Written by Stephane Carrez (Stephane.Carrez@gmail.com)
--  SPDX-License-Identifier: Apache-2.0
-----------------------------------------------------------------------

with Util.Tests;
package Util.Encoders.SHA3.Tests is

   procedure Add_Tests (Suite : in Util.Tests.Access_Test_Suite);

   type Test is new Util.Tests.Test with null record;

   --  Test the Rate, Digest_Size and Is_XOF functions.
   procedure Test_Algorithm_Info (T : in out Test);

   --  Test the FIPS 202 SHA3 known-answer vectors (empty, "abc", multi-block message).
   procedure Test_SHA3_Vectors (T : in out Test);

   --  Test the SHAKE known-answer vectors.
   procedure Test_SHAKE_Vectors (T : in out Test);

   --  Test the padding edge cases (message length equal to the rate or rate - 1).
   procedure Test_Padding_Edges (T : in out Test);

   --  Test SHAKE long outputs (several squeeze blocks).
   procedure Test_SHAKE_Long_Output (T : in out Test);

   --  Test incremental Update calls with odd chunk sizes.
   procedure Test_Incremental (T : in out Test);

   --  Test extracting the SHAKE output with several Squeeze calls.
   procedure Test_Streaming_Squeeze (T : in out Test);

end Util.Encoders.SHA3.Tests;
