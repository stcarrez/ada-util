-----------------------------------------------------------------------
--  util-encoders-der-tests - DER encoding/decoding tests
--  Copyright (C) 2026 Stephane Carrez
--  Written by Stephane Carrez (Stephane.Carrez@gmail.com)
--  SPDX-License-Identifier: Apache-2.0
-----------------------------------------------------------------------

with Util.Tests;
package Util.Encoders.DER.Tests is

   procedure Add_Tests (Suite : in Util.Tests.Access_Test_Suite);

   type Test is new Util.Tests.Test with null record;

   --  Test the DER reader on a known PKCS#8 structure.
   procedure Test_Decode (T : in out Test);

   --  Test the DER writer and read back the produced elements.
   procedure Test_Encode (T : in out Test);

   --  Test that malformed DER input is rejected.
   procedure Test_Decode_Error (T : in out Test);

end Util.Encoders.DER.Tests;
