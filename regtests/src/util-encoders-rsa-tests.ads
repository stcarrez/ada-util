-----------------------------------------------------------------------
--  util-encoders-rsa-tests - RSA function tests
--  Copyright (C) 2026 Stephane Carrez
--  Written by Stephane Carrez (Stephane.Carrez@gmail.com)
--  SPDX-License-Identifier: Apache-2.0
-----------------------------------------------------------------------

with Util.Tests;
package Util.Encoders.RSA.Tests is

   procedure Add_Tests (Suite : in Util.Tests.Access_Test_Suite);

   type Test is new Util.Tests.Test with null record;

   --  Test RSASSA-PKCS1-v1_5 signature with SHA-256 and SHA-512 (RFC 8017 vectors).
   procedure Test_RSA_Sign (T : in out Test);

   --  Test RSASSA-PKCS1-v1_5 signature verification.
   procedure Test_RSA_Verify (T : in out Test);

   --  Test RSAES-PKCS1-v1_5 encryption and decryption.
   procedure Test_RSA_Encrypt (T : in out Test);

   --  Test the key loading validation.
   procedure Test_RSA_Load_Key (T : in out Test);

   --  Test loading a public key from its DER encoding (SPKI and PKCS#1 forms).
   procedure Test_RSA_Load_Public_DER (T : in out Test);

   --  Test loading a private key from its DER encoding (PKCS#8 and PKCS#1 forms).
   procedure Test_RSA_Load_Private_DER (T : in out Test);

   --  Test that malformed DER key content is rejected.
   procedure Test_RSA_Load_DER_Error (T : in out Test);

end Util.Encoders.RSA.Tests;
