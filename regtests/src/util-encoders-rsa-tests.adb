-----------------------------------------------------------------------
--  util-encoders-rsa-tests - RSA function tests
--  Copyright (C) 2026 Stephane Carrez
--  Written by Stephane Carrez (Stephane.Carrez@gmail.com)
--  SPDX-License-Identifier: Apache-2.0
-----------------------------------------------------------------------

with Util.Test_Caller;
with Util.Strings.Transforms;
with Util.Encoders.Random.Pseudo;

package body Util.Encoders.RSA.Tests is

   use Util.Tests;

   package Caller is new Util.Test_Caller (Test, "Encoders.RSA");

   Hex_Dec : constant Util.Encoders.Decoder := Util.Encoders.Create ("hex");
   Hex_Enc : constant Util.Encoders.Encoder := Util.Encoders.Create ("hex");

   --  A 2048-bit RSA key and reference vectors produced with the Python
   --  'cryptography' package (RSASSA-PKCS1-v1_5 / RSAES-PKCS1-v1_5).
   N : constant String :=
     ("bcba2fe1262ab67ce89b803fbe1fa18dc409f376d7dfbaa65c397225f201455a"
      & "82a873e0eba51813f233bc6ba768b68de062edb5ec1d045918a8f0b851190e2e"
      & "153990367f53b8a764aaec9314d64ca0d0684adc5ad89c3d808fb4cd8906bb4a"
      & "45899a543bf72754352f1a4b683586c930845b9cf8bc4c0df670d265701f84a6"
      & "1f2f48d117926f53a9e0a7e33db4d538a4dcf1950715cc4e426d5b1187703ab1"
      & "67c910373bcb049b2ea0d5e9116d9b531bd5afc81d98cc419b3389207082dba3"
      & "33a25f052ae134bbc59fc3896fc5c444329609662a1c15677939179287ae4917"
      & "aad2385b8806803f1cc8a79474151842bbbbeb8533c674300286c6f98b1fb039");
   E : constant String :=
     ("010001");
   D : constant String :=
     ("39da7176f9763a7ecbe76f471b0723450c0568e6d38237fb6b6608c1ed0fcaac"
      & "d644c150ffab9a57f2f53d1b5b345451e5a92de988b9d46d638bd64f0a3d3e05"
      & "8e6818f73bccf45c0c1601738cfdac7bd7a740db8fd5baff777b9617339c26a9"
      & "bbeb54ade1bc0008664d4c283587c30bc59dad5fcf3819b0660d6bd1c0af48c0"
      & "04e79c7cf5eac08529044fe2e48520dae703692630f22369f6c00315d3534c30"
      & "f8b980ee939c72c533887474125f06e4750948dca6cf053982a15508d2f0e99e"
      & "c4a983685f37bf789dd1d0f3947cb3b1daec64c99f79c960dccae6d4f3c721b7"
      & "38abc96c631648e8c3fd6b56b022404ecdbcb194b5a72d2ee231212c3cc7aea9");
   MSG : constant String :=
     ("48656c6c6f205253412066726f6d20416461205574696c697479204c69627261"
      & "727921205369676e656420616e6420656e637279707465642077697468205253"
      & "4120504b435323312076312e352e");
   SIG256 : constant String :=
     ("7d51a69ea8d1157c1af2b0d0d3aae1fc4088ac53b1f94eaea0574444fb2e33c5"
      & "5236cc6ee20bacf2c59388f5d3540c42c05520cef385254e475f4c3ada15d2c4"
      & "a64ba0d958da0965da2acef48c11455ca5929c099486f173ba2a3a5f8c273c45"
      & "0dca135cc28760e43b5e1d6f90a3eaa577ab097e219a96ab0f782c91b380a8aa"
      & "c1918ac3f4fbef3e4a11d2766845bae24b0a172c205a232243f6c86fd6927a22"
      & "d9eeea920d4c4223a108def6992d303c0a45c708a657bc41d2b8e6f44415fc36"
      & "52ab4ab2564a7d15c1bb15da12348e7f5eda8fc8bdfe3b365072a5c62b28f113"
      & "db5129bff77208c482d4531c91eb18e09d07769fdcd0c1eef5bfbc4ef9eb4def");
   SIG512 : constant String :=
     ("522da18151bd418b916a5745e670fd8af80afd06e6e1c67c8ba28a0b697c3104"
      & "875871011a2f7e3d2e4fae8cd93acabcaaa7efec7d3426b9b833c71e20ad7619"
      & "d3f344e8dc1c10cdbfb72d1c82e540a0e4adbbac507382203ae9a771e208a633"
      & "1a1bbd39aa19678c245bc0e7f17143e97a2e62cd789e53d6abc2151235898f62"
      & "2c4a86c4abecd1384c4cb3d268f18c7d419e5ce2e436d50a5a8bd7c4784f23ec"
      & "0c5d8e548c5b79aa1fdb684a69d9733704d4b33c40f8751280b9f8be878b2e1c"
      & "58dfb454bf715775f6dddd0d2f4c55ee905a429b39722b5911fc79a387e6700d"
      & "6cfb614ccbc8079d31ce41357502acc948d7783a184781097dc94c6679e92b0c");
   CT : constant String :=
     ("3c207b3859d3e5618f38138226cc5ad62769c35d736cc2e7cbe024efbe1c6dcf"
      & "b08ce0144b09fc44ee2e6d00be02c30279329671077d81e83bc8d6c208209854"
      & "1460fe17eb8961ee906ef6c2c75e1fe246e73aea080528a30b8c99c05427e51d"
      & "4db9c3b6a61e837bb9d680b87892026cbd6da0cda80534585597a6872fc03eec"
      & "f4e7dc549e5aa4d03405123b801c82f79708fb3f9ca62bf4b21ffe506ff7345e"
      & "5ce916c4b11b74fc878a93e2bc7cd4fc55825ac3f694276524b5ee7007c5a2e9"
      & "87a62f58e06a29218bb5a43360eee5a50a2a5db2037cd02a1c3c454f67104116"
      & "2314eaecaa9f03cfd747afe6841fda911353d48fb47a3729c07294c45cb9eefd");

   --  DER of the X.509 SubjectPublicKeyInfo (PEM PUBLIC KEY) for the test key.
   DER_Pub_Spki : constant String :=
     ("30820122300d06092a864886f70d01010105000382010f003082010a02820101"
      & "00b4b4efebc4c89a65c1e04e8573c3bf75bf7d28f9214a1f7f8f18aa73925575"
      & "7b1acdaa4bd66845dc392a86d6fd3e64c8dfed93ac6ddb1778fc438552b685bf"
      & "2818647bddb0e4d786aa66a142ffd12425b67fa7237a7e7779dfb993e63cf7fd"
      & "3b42a6f162d54f1cef70eff0501d02088898a0dab009fd44c1264996266a941e"
      & "eaedec39ae7f80fd0e8346ee1253906e84ab49e24202111be802f329e9d088c3"
      & "38f22b203be4c53dd5428e3aac88a376662a89255b4297787bf2ef35895c47fb"
      & "a89dc4d9afbda496bc1fb891e31bd37dc1bc6a6d3968966fb63c33ac00b0e863"
      & "4e90ebf83c57a6114b5eda507b3d26e5a7972ca946b02d25cb9ccfad282550d8"
      & "490203010001");

   --  DER of the PKCS#1 RSAPublicKey (PEM RSA PUBLIC KEY) for the test key.
   DER_Pub_Pkcs1 : constant String :=
     ("3082010a0282010100b4b4efebc4c89a65c1e04e8573c3bf75bf7d28f9214a1f"
      & "7f8f18aa739255757b1acdaa4bd66845dc392a86d6fd3e64c8dfed93ac6ddb17"
      & "78fc438552b685bf2818647bddb0e4d786aa66a142ffd12425b67fa7237a7e77"
      & "79dfb993e63cf7fd3b42a6f162d54f1cef70eff0501d02088898a0dab009fd44"
      & "c1264996266a941eeaedec39ae7f80fd0e8346ee1253906e84ab49e24202111b"
      & "e802f329e9d088c338f22b203be4c53dd5428e3aac88a376662a89255b429778"
      & "7bf2ef35895c47fba89dc4d9afbda496bc1fb891e31bd37dc1bc6a6d3968966f"
      & "b63c33ac00b0e8634e90ebf83c57a6114b5eda507b3d26e5a7972ca946b02d25"
      & "cb9ccfad282550d8490203010001");

   --  DER of the PKCS#8 PrivateKeyInfo (PEM PRIVATE KEY) for the test key.
   DER_Priv_Pkcs8 : constant String :=
     ("308204bd020100300d06092a864886f70d0101010500048204a7308204a30201"
      & "000282010100b4b4efebc4c89a65c1e04e8573c3bf75bf7d28f9214a1f7f8f18"
      & "aa739255757b1acdaa4bd66845dc392a86d6fd3e64c8dfed93ac6ddb1778fc43"
      & "8552b685bf2818647bddb0e4d786aa66a142ffd12425b67fa7237a7e7779dfb9"
      & "93e63cf7fd3b42a6f162d54f1cef70eff0501d02088898a0dab009fd44c12649"
      & "96266a941eeaedec39ae7f80fd0e8346ee1253906e84ab49e24202111be802f3"
      & "29e9d088c338f22b203be4c53dd5428e3aac88a376662a89255b4297787bf2ef"
      & "35895c47fba89dc4d9afbda496bc1fb891e31bd37dc1bc6a6d3968966fb63c33"
      & "ac00b0e8634e90ebf83c57a6114b5eda507b3d26e5a7972ca946b02d25cb9ccf"
      & "ad282550d84902030100010282010003760533d999a2d2663194d36bc2e65026"
      & "7b75527b339e1c3d74d79be87936f63003dbcf81730f1124c3a6a03d6ab437b5"
      & "893ecc879b47026ffe1e3d360624572bb618a4bcf7a469f2ff784bce16417d85"
      & "96ac3af5849b51740a6155ab2f2fe9925bdbf04732b169f91a915a841f0c3935"
      & "dcd12a1c10de9ff3eafc236ece638957061183b7d3a5fd6841b9823ef6b6737c"
      & "12b04bbc839e9bdb445a2310123089b27ad4a85a1cb8976f0da3c81ef49c3e9e"
      & "c8eeaa11d9944b680f59466eae396ca7a7c6bdd28a6679432fdd0fc78f297b64"
      & "68bf5be27a41aaf32749210acc9479607ec949f99d0932950c802dd04a1746ce"
      & "fe8af39988dbff5688f609ababaad102818100e3a7b827880c3b13e79aeaeadf"
      & "ce106546404954d54b4318a80bd78bfb50caa94c5bc7d98c0a239d34ec3084ba"
      & "d2790091b95f757893e37b1cb24fe54c7be56ded522e5220f788879849320964"
      & "b5b07003f973f95dfdb5e6d196e6d1d7c4595fc13f18ff863781f60eb99a2ced"
      & "26a4955a91fa3432a7abe5852ddff78c2bb1d102818100cb34c916dc4186f312"
      & "35448484c149ef0db621cad6ec1459f06854d2a30e0dcfe1417848384e0caacb"
      & "f459a8eebb8f4b0f751a1ec19cf7331f8e91fb1f9d2828b556fa8bd35fcc4545"
      & "6c480d75c32570acd483bf75698631b9117505efd4b05d7187084363d09d0f0d"
      & "89c26fb2e4d162f21dc227adaffe45f13a780a0d37a4f902818069d1a920fef5"
      & "2874dd203e7804a5e52b1e177dbea8127ed2b43224f415527d916a43f34664f8"
      & "c58b2a716b3017230449c672d3336863ddc679154d5bf94c51dde20564309ad0"
      & "54af2a934365e86127ed397bb773bf43d24cc339907b13ff59c7cfacc3b2eab1"
      & "5c808261b58f928076da51aa2f121a45a3fa61086ce5c54afe3102818100b748"
      & "dd37e962913e1d663e6ee8ef0ea8b84d571d85cd5a6de511b5b067b1fd734b51"
      & "aa1439f4ec2801de5c20ab7431431aa61cf130e14b76a9380723e2d7f5a90227"
      & "79c534da6b7cefa9433420cbebb13db2514317bc1e762adf3c1626c4486f803e"
      & "b38d55328cf74ed6bab1d541de3ac8f75e703b914a5ffbbd2918a7e350c10281"
      & "8062c28769abccceaf3f00140f5463bc1d5c48632f200ce3b084adfebbc61a44"
      & "599704174ff1df9925b0f35729911cd145c6230a076a5096c8df764e31baef54"
      & "e01e9082c8020badcc94b8a5413d7cda2f0d943006a62dc943d1ee33bc687418"
      & "7b41e299254576ee654cef3463961e67351fcb0217e8b0836aaded2d538cfa02"
      & "3c");

   --  DER of the PKCS#1 RSAPrivateKey (PEM RSA PRIVATE KEY) for the test key.
   DER_Priv_Pkcs1 : constant String :=
     ("308204a30201000282010100b4b4efebc4c89a65c1e04e8573c3bf75bf7d28f9"
      & "214a1f7f8f18aa739255757b1acdaa4bd66845dc392a86d6fd3e64c8dfed93ac"
      & "6ddb1778fc438552b685bf2818647bddb0e4d786aa66a142ffd12425b67fa723"
      & "7a7e7779dfb993e63cf7fd3b42a6f162d54f1cef70eff0501d02088898a0dab0"
      & "09fd44c1264996266a941eeaedec39ae7f80fd0e8346ee1253906e84ab49e242"
      & "02111be802f329e9d088c338f22b203be4c53dd5428e3aac88a376662a89255b"
      & "4297787bf2ef35895c47fba89dc4d9afbda496bc1fb891e31bd37dc1bc6a6d39"
      & "68966fb63c33ac00b0e8634e90ebf83c57a6114b5eda507b3d26e5a7972ca946"
      & "b02d25cb9ccfad282550d84902030100010282010003760533d999a2d2663194"
      & "d36bc2e650267b75527b339e1c3d74d79be87936f63003dbcf81730f1124c3a6"
      & "a03d6ab437b5893ecc879b47026ffe1e3d360624572bb618a4bcf7a469f2ff78"
      & "4bce16417d8596ac3af5849b51740a6155ab2f2fe9925bdbf04732b169f91a91"
      & "5a841f0c3935dcd12a1c10de9ff3eafc236ece638957061183b7d3a5fd6841b9"
      & "823ef6b6737c12b04bbc839e9bdb445a2310123089b27ad4a85a1cb8976f0da3"
      & "c81ef49c3e9ec8eeaa11d9944b680f59466eae396ca7a7c6bdd28a6679432fdd"
      & "0fc78f297b6468bf5be27a41aaf32749210acc9479607ec949f99d0932950c80"
      & "2dd04a1746cefe8af39988dbff5688f609ababaad102818100e3a7b827880c3b"
      & "13e79aeaeadfce106546404954d54b4318a80bd78bfb50caa94c5bc7d98c0a23"
      & "9d34ec3084bad2790091b95f757893e37b1cb24fe54c7be56ded522e5220f788"
      & "879849320964b5b07003f973f95dfdb5e6d196e6d1d7c4595fc13f18ff863781"
      & "f60eb99a2ced26a4955a91fa3432a7abe5852ddff78c2bb1d102818100cb34c9"
      & "16dc4186f31235448484c149ef0db621cad6ec1459f06854d2a30e0dcfe14178"
      & "48384e0caacbf459a8eebb8f4b0f751a1ec19cf7331f8e91fb1f9d2828b556fa"
      & "8bd35fcc45456c480d75c32570acd483bf75698631b9117505efd4b05d718708"
      & "4363d09d0f0d89c26fb2e4d162f21dc227adaffe45f13a780a0d37a4f9028180"
      & "69d1a920fef52874dd203e7804a5e52b1e177dbea8127ed2b43224f415527d91"
      & "6a43f34664f8c58b2a716b3017230449c672d3336863ddc679154d5bf94c51dd"
      & "e20564309ad054af2a934365e86127ed397bb773bf43d24cc339907b13ff59c7"
      & "cfacc3b2eab15c808261b58f928076da51aa2f121a45a3fa61086ce5c54afe31"
      & "02818100b748dd37e962913e1d663e6ee8ef0ea8b84d571d85cd5a6de511b5b0"
      & "67b1fd734b51aa1439f4ec2801de5c20ab7431431aa61cf130e14b76a9380723"
      & "e2d7f5a9022779c534da6b7cefa9433420cbebb13db2514317bc1e762adf3c16"
      & "26c4486f803eb38d55328cf74ed6bab1d541de3ac8f75e703b914a5ffbbd2918"
      & "a7e350c102818062c28769abccceaf3f00140f5463bc1d5c48632f200ce3b084"
      & "adfebbc61a44599704174ff1df9925b0f35729911cd145c6230a076a5096c8df"
      & "764e31baef54e01e9082c8020badcc94b8a5413d7cda2f0d943006a62dc943d1"
      & "ee33bc6874187b41e299254576ee654cef3463961e67351fcb0217e8b0836aad"
      & "ed2d538cfa023c");

   --  Reference SHA-256 signature of MSG (openssl dgst -sha256 -sign).
   Sig_Der_256 : constant String :=
     ("afe43be43ae58c41fab0a2bb880f41a5bd398322fa7a43a44f0c76dd014248a2"
      & "e630cd151b9f66e5aaeace8e8f54dd257f010afafb0c88402e1b2c33798136b7"
      & "79efeba3c4cc62ddf0e734e8a9bbda587c29e3a376fc8b963fefb86449d14486"
      & "88af72be18c391292dbd27a81ba398073664d1116f308c411a7a60db5d56a916"
      & "179105a4decaac5a5813eea476f835227c0afe0b0a5063fecb9bbfc4e69710ad"
      & "7dac81692b317fb32adaa7a4555c68e26dec39d99376ebf4e9ba384fc5b47937"
      & "56d3685b79feabc9b97e4ea056aa38c1a24fac334f5ff6b4f0fb7b6feaee05a5"
      & "1050a386781d04a01b7b07e3bb0b556de0d0d21f0cfda80da59d1cd47db0f0ad");

   --  Reference SHA-512 signature of MSG (openssl dgst -sha512 -sign).
   Sig_Der_512 : constant String :=
     ("8de28616b3160d05c7b72bf1e7953ee547be8dae5ae28b681bdb187f358e1c38"
      & "e25521d8ebb352d68cbe66952c2419adadb9e5d1990fdfc32d52d3e3b6f32647"
      & "cfc86f0a5dff10eacc4bad58f2beed66a3e075a37ab55870838477c61d2f9864"
      & "b77374257e57a83e63f7bda13583a04d9016ca1314ba08df51f80804423b4111"
      & "9a882d39a6458d4d0ae85ef6c33e977f96a33faa0037db843a0d58cadce56873"
      & "43725615d7f45a27cbbb7423dff0b158cad1c8aa1b3f5420d3a429c245d98f62"
      & "e434d455d6bb47b33c730a6f4046c3eb13bb904bb729de8a1944ecd38bc9d01a"
      & "dfe1c87e25b06fa04d8afe5fa6364970a04951f5be57ff5b6b1bb5283bf56938");

   function From_Hex (S : in String) return Stream_Element_Array is
      (Hex_Dec.Decode_Binary (S));

   function To_Hex (D : in Stream_Element_Array) return String is
      (Util.Strings.Transforms.To_Lower_Case (Hex_Enc.Encode_Binary (D)));

   Pub  : constant Public_Key := Load_Public_Key (From_Hex (N), From_Hex (E));
   Priv : constant Private_Key := Load_Private_Key (From_Hex (N), From_Hex (D));

   procedure Add_Tests (Suite : in Util.Tests.Access_Test_Suite) is
   begin
      Caller.Add_Test (Suite, "Test Util.Encoders.RSA.Sign",
                       Test_RSA_Sign'Access);
      Caller.Add_Test (Suite, "Test Util.Encoders.RSA.Verify",
                       Test_RSA_Verify'Access);
      Caller.Add_Test (Suite, "Test Util.Encoders.RSA.Encrypt/Decrypt",
                       Test_RSA_Encrypt'Access);
      Caller.Add_Test (Suite, "Test Util.Encoders.RSA.Load_Key",
                       Test_RSA_Load_Key'Access);
      Caller.Add_Test (Suite, "Test Util.Encoders.RSA.Load_Public_DER",
                       Test_RSA_Load_Public_DER'Access);
      Caller.Add_Test (Suite, "Test Util.Encoders.RSA.Load_Private_DER",
                       Test_RSA_Load_Private_DER'Access);
      Caller.Add_Test (Suite, "Test Util.Encoders.RSA.Load_DER_Error",
                       Test_RSA_Load_DER_Error'Access);
   end Add_Tests;

   --  ------------------------------
   --  Test RSASSA-PKCS1-v1_5 signature with SHA-256 and SHA-512.
   --  ------------------------------
   procedure Test_RSA_Sign (T : in out Test) is
      Message : constant Stream_Element_Array := From_Hex (MSG);
   begin
      Assert_Equals (T, Natural (256), Natural (Key_Length (Pub)), "Invalid key length");
      Assert_Equals (T, SIG256, To_Hex (Sign (Priv, Message)),
                     "Invalid RSA-SHA256 signature");
      Assert_Equals (T, SIG512, To_Hex (Sign (Priv, Message, SHA_512)),
                     "Invalid RSA-SHA512 signature");
   end Test_RSA_Sign;

   --  ------------------------------
   --  Test RSASSA-PKCS1-v1_5 signature verification.
   --  ------------------------------
   procedure Test_RSA_Verify (T : in out Test) is
      Message : constant Stream_Element_Array := From_Hex (MSG);
      Sig_256 : constant Stream_Element_Array := From_Hex (SIG256);
      Sig_512 : constant Stream_Element_Array := From_Hex (SIG512);
      Short   : constant Stream_Element_Array (1 .. 100) := [others => 16#AA#];
      Big_Sig : constant Stream_Element_Array (1 .. 256) := [others => 16#FF#];
   begin
      T.Assert (Verify (Pub, Message, Sig_256), "SHA256 signature not verified");
      T.Assert (Verify (Pub, Message, Sig_512, SHA_512), "SHA512 signature not verified");
      T.Assert (not Verify (Pub, From_Hex ("00"), Sig_256),
                "Tampered message accepted");
      T.Assert (not Verify (Pub, Message, Short),
                "Short signature accepted");
      T.Assert (not Verify (Pub, Message, Big_Sig),
                "Signature >= modulus accepted");
      --  A signature made with another message must not verify.
      T.Assert (not Verify (Pub, From_Hex ("00"), Sign (Priv, Message)),
                "Wrong message signature accepted");
   end Test_RSA_Verify;

   --  ------------------------------
   --  Test RSAES-PKCS1-v1_5 encryption and decryption.
   --  ------------------------------
   procedure Test_RSA_Encrypt (T : in out Test) is
      Message : constant Stream_Element_Array := From_Hex (MSG);
      Ref_Ct  : constant Stream_Element_Array := From_Hex (CT);
      Rand    : Util.Encoders.Random.Pseudo.Pseudo_Generator;
      Enc     : constant Stream_Element_Array := Encrypt (Pub, Rand, Message);
      Decrypted     : Stream_Element_Array
        (1 .. Ada.Streams.Stream_Element_Offset (Message'Length));
      Status      : Boolean;
   begin
      Assert_Equals (T, 256, Integer (Enc'Length), "Invalid ciphertext length");

      --  Decrypt the reference ciphertext produced by the Python package.
      Status := Decrypt (Priv, Ref_Ct, Decrypted);
      T.Assert (Status, "Reference ciphertext not decrypted");
      T.Assert (Decrypted = Message, "Decrypted message mismatch");

      --  Encrypt/decrypt round trip.
      Status := Decrypt (Priv, Enc, Decrypted);
      T.Assert (Status, "Round trip decryption failed");
      T.Assert (Decrypted = Message, "Round trip message mismatch");

      --  A tampered ciphertext must be rejected.
      declare
         Bad : Stream_Element_Array := Enc;
      begin
         Bad (Bad'First + 40) := Bad (Bad'First + 40) xor 1;
         Status := Decrypt (Priv, Bad, Decrypted);
         T.Assert (not Status, "Tampered ciphertext accepted");
         T.Assert (Decrypted = Message, "Round trip message mismatch");
      end;

      --  Wrong data length must be rejected.
      declare
         Short : constant Stream_Element_Array (1 .. 100) := [others => 0];
      begin
         Status := Decrypt (Priv, Short, Decrypted);
         T.Assert (not Status, "Short ciphertext accepted");
      end;

      --  A message too large for the key must raise Encoding_Error.
      declare
         Long_Msg : constant Stream_Element_Array (1 .. 246) := [others => 16#41#];
         Dummy    : Stream_Element_Array (1 .. 1);
      begin
         Dummy := Encrypt (Pub, Rand, Long_Msg);
         Util.Tests.Fail (T, "No Encoding_Error raised for a too long message");
      exception
         when Encoding_Error =>
            null;
      end;
   end Test_RSA_Encrypt;

   --  ------------------------------
   --  Test the key loading validation.
   --  ------------------------------
   procedure Test_RSA_Load_Key (T : in out Test) is
   begin
      --  Even modulus must be rejected (Montgomery requires an odd modulus).
      declare
         Even_N : constant Stream_Element_Array (1 .. 4) := [16#10#, 16#00#, 16#00#, 16#02#];
         Dummy  : Public_Key;
      begin
         Dummy := Load_Public_Key (Even_N, From_Hex (E));
         Util.Tests.Fail (T, "No Encoding_Error raised for an even modulus");
      exception
         when Encoding_Error =>
            null;
      end;

      --  Empty modulus must be rejected.
      declare
         Empty_N : constant Stream_Element_Array (1 .. 0) := [others => 0];
         Dummy   : Public_Key;
      begin
         Dummy := Load_Public_Key (Empty_N, From_Hex (E));
         Util.Tests.Fail (T, "No Encoding_Error raised for an empty modulus");
      exception
         when Encoding_Error =>
            null;
      end;
   end Test_RSA_Load_Key;


   --  ------------------------------
   --  Test loading a public key from its DER encoding (SPKI and PKCS#1 forms).
   --  ------------------------------
   procedure Test_RSA_Load_Public_DER (T : in out Test) is
      Message : constant Stream_Element_Array := From_Hex (MSG);
      Sig256  : constant Stream_Element_Array := From_Hex (Sig_Der_256);
      Sig512  : constant Stream_Element_Array := From_Hex (Sig_Der_512);
   begin
      declare
         Pub : constant Public_Key := Load_Public_Key (From_Hex (DER_Pub_Spki));
      begin
         Assert_Equals (T, Natural (256), Natural (Key_Length (Pub)),
                        "Invalid SPKI key length");
         T.Assert (Verify (Pub, Message, Sig256),
                   "SPKI public key does not verify the SHA256 signature");
         T.Assert (Verify (Pub, Message, Sig512, SHA_512),
                   "SPKI public key does not verify the SHA512 signature");
      end;
      declare
         Pub : constant Public_Key := Load_Public_Key (From_Hex (DER_Pub_Pkcs1));
      begin
         Assert_Equals (T, Natural (256), Natural (Key_Length (Pub)),
                        "Invalid PKCS#1 public key length");
         T.Assert (Verify (Pub, Message, Sig256),
                   "PKCS#1 public key does not verify the SHA256 signature");
      end;
   end Test_RSA_Load_Public_DER;

   --  ------------------------------
   --  Test loading a private key from its DER encoding (PKCS#8 and PKCS#1
   --  forms) and signing with it.
   --  ------------------------------
   procedure Test_RSA_Load_Private_DER (T : in out Test) is
      Message : constant Stream_Element_Array := From_Hex (MSG);
   begin
      declare
         Priv : constant Private_Key := Load_Private_Key (From_Hex (DER_Priv_Pkcs8));
      begin
         Assert_Equals (T, Natural (256), Natural (Key_Length (Priv)),
                        "Invalid PKCS#8 key length");
         Assert_Equals (T, Sig_Der_256, To_Hex (Sign (Priv, Message)),
                        "Invalid PKCS#8 RSA-SHA256 signature");
         Assert_Equals (T, Sig_Der_512, To_Hex (Sign (Priv, Message, SHA_512)),
                        "Invalid PKCS#8 RSA-SHA512 signature");
      end;
      declare
         Priv : constant Private_Key := Load_Private_Key (From_Hex (DER_Priv_Pkcs1));
      begin
         Assert_Equals (T, Natural (256), Natural (Key_Length (Priv)),
                        "Invalid PKCS#1 private key length");
         Assert_Equals (T, Sig_Der_256, To_Hex (Sign (Priv, Message)),
                        "Invalid PKCS#1 RSA-SHA256 signature");
      end;
   end Test_RSA_Load_Private_DER;

   --  ------------------------------
   --  Test that malformed DER key content is rejected with Encoding_Error.
   --  ------------------------------
   procedure Test_RSA_Load_DER_Error (T : in out Test) is
      Data : constant Stream_Element_Array := From_Hex (DER_Pub_Spki);
   begin
      --  Truncated DER must be rejected.
      declare
         Bad : constant Stream_Element_Array := Data (Data'First .. Data'Last - 5);
      begin
         declare
            Pub : constant Public_Key := Load_Public_Key (Bad);
         begin
            if Key_Length (Pub) > 0 then
               Util.Tests.Fail (T, "No Encoding_Error raised for truncated DER");
            end if;
         end;
      exception
         when Encoding_Error =>
            null;
      end;

      --  Empty SEQUENCE must be rejected.
      declare
         Bad : constant Stream_Element_Array := [16#30#, 16#00#];
      begin
         declare
            Pub : constant Public_Key := Load_Public_Key (Bad);
         begin
            if Key_Length (Pub) > 0 then
               Util.Tests.Fail (T, "No Encoding_Error raised for an empty SEQUENCE");
            end if;
         end;
      exception
         when Encoding_Error =>
            null;
      end;

      --  A private key with a bad version INTEGER must be rejected.
      declare
         procedure Load_Bad_Version;

         Bad : constant Stream_Element_Array := [16#30#, 16#03#, 16#02#, 16#01#, 16#05#];

         procedure Load_Bad_Version is
            Priv : constant Private_Key := Load_Private_Key (Bad);
         begin
            if Key_Length (Priv) = 256 then
               Util.Tests.Fail (T, "No Encoding_Error raised for a bad key version");
            end if;
         end Load_Bad_Version;
      begin
         Load_Bad_Version;
      exception
         when Encoding_Error =>
            null;
      end;
   end Test_RSA_Load_DER_Error;

end Util.Encoders.RSA.Tests;
