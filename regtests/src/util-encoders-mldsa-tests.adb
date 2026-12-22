-----------------------------------------------------------------------
--  util-encoders-mldsa-tests - ML-DSA function tests
--  Copyright (C) 2026 Stephane Carrez
--  Written by Stephane Carrez (Stephane.Carrez@gmail.com)
--  SPDX-License-Identifier: Apache-2.0
-----------------------------------------------------------------------

with Util.Encoders.Random.Pseudo;
with Util.Test_Caller;

package body Util.Encoders.MLDSA.Tests is


   package Caller is new Util.Test_Caller (Test, "Encoders.MLDSA");

   Hex_Dec : constant Util.Encoders.Decoder := Util.Encoders.Create ("hex");
   Hex_Enc : constant Util.Encoders.Encoder := Util.Encoders.Create ("hex");

   --  Known-answer vector from the wycheproof ML-DSA-44 sign_seed test group
   --  (deterministic signing, rnd = 0, empty context string).
   KAT_Seed : constant String := "2A2A2A2A2A2A2A2A2A2A2A2A2A2A2A2A2A2A2A2A2A2A2A2A2A2A2A2A2A2A"
                                 & "2A2A";
   KAT_Pk : constant String := "DB9AC67708F2BA0FAC1F92BD802F9BE89ECAB966FEEF59872A1A9AC90B11"
                                 & "11170A561290AE86B13968F2506023C014BA09FA449A26E4E9D35595E739"
                                 & "86506CC8790E4D07A94D6C736F7AE78CC5E3E3CF025CE06A09252BEF97FE"
                                 & "92E94CBD107B1844D1A7C690D88BFF9E9336F8F58E0BD5EE384DE9C7FFBB"
                                 & "149A6FCD87C77288601D8843E28E0C7A60149D02EBC57B183C39888D98B6"
                                 & "1CD8AD48135DDB8A1666743BB689F44C1A92D52017B6A8FA493EEB839DFF"
                                 & "B086A9A6C399B194A52F0E4164C96FF8A2A54337DE24350A866B5FE41952"
                                 & "57778E72511221778F1EAE5FA93ED3532F696B9B0767ADED85F62EA31102"
                                 & "7C7F5FC4182DCD2864B1C26BD6DCF72EBDEDF70471327BE0EA1C2AE53E46"
                                 & "489C6DBEFA512A78FDD7BE0AD3ADA16A7F7B1ECE49817B44868A2CC234BF"
                                 & "DBA556C32CC92EC2C5E8A5D206F2E4EE372D41681E67D1B7E7B0061870C5"
                                 & "7F600FAFCA85F98AED8CE4BA76BBA961F9ED56E563220D3CED853B6B28E7"
                                 & "527DA0E0912BC932A23C8BAB811429BBB4D49B2770BCDA44ABB932B11C0A"
                                 & "5866409FCE39FED2B459C86C8F6E1AB0AEFC5879503F4B21A49B4B2DE676"
                                 & "0C9B6AAF041144A656A26AF39F4578E1D482DDC1360EF751D9784B860EC3"
                                 & "73D415360FE99F32E126A2AC1243430E8BED1BC90B19B3D219C2712EDCF8"
                                 & "1C44B4331F6421088E662B695E1FD8FA5091F616AB60AF70F159B63368F1"
                                 & "AC60D77B279ED47EF7F24EC2044BB6C2BC76D933ECD568F7E663392AFC1D"
                                 & "335ABAC6C03670ADF87747DDE90052F5CD45F7D30F43A4DC3C500CEB658F"
                                 & "CE235C171240BACA1B5A14733D774B9416C540F53EB83481AFC98344B12A"
                                 & "4309E6222B08D978430467497010314C6F6B8CAF65361C216106395275A6"
                                 & "7D7500DBC120F7918C6F8DB7AA63FA965B4A22C70DC88F727D768CE2BFC7"
                                 & "597FD470184E1C59A6B2E1204CC8C3D052C594D5771E0CCC8CFB191F4703"
                                 & "8B1C0672F07CAF4747562D3D76A9816FB1DEF1391CF0F05FCDBF2A0EB6C2"
                                 & "1AC24B26E74EE403133E80A79313DDB02C1FA386C6DD1D420195343E3A10"
                                 & "4AFF6D60887F7304FA9E3BB59BB55F820DD85B1445C54E9A38DC1C7F3B88"
                                 & "EB36A9F48D13455E51C934825FF3CD8BEDB2B5422344120399EEF83A360B"
                                 & "83440EBDD8EA6E01C95159E3735BB4408500CAA785CA4049891C7331C4EA"
                                 & "31AD9060ECE768FD339E6904F88E27BAD3B28845687BE2CC9314F300FDA5"
                                 & "6FE3FF2508E54C59123B068F86FE00213D5AF8DA1B1735423ED688F097C3"
                                 & "06DBC121B81F532FCAF872D9F80596642295D6E4BEAD478644081618AB90"
                                 & "3B39E9B5E7CC0B5F2742D8337B18D4AD4788DB7443E946CAFC1762A5DA84"
                                 & "070E8C2FD86D6C633F0B44EE234BA11B9E1440C94A08D043701527969040"
                                 & "5353059020FD2F58F15DAB18754177244ADFB81CEAB79C7840BF3884A3D3"
                                 & "64AFC8C453A425FD8C5378EAA7445F8C6256BFBD03A66C53E8CF27E2C52F"
                                 & "14EF3294AFE79CDA408F5DFF933CA0211A78A4E3BE3D9A932558ED71ED19"
                                 & "BBB57F87937FA3D4A78128491FF096A261045BDD186325C42CAA8C756419"
                                 & "5A4D2499A1C17D21A52D1AACD221D9C8A1866963A20390F2FD43DCF56B30"
                                 & "8A1C01C38091FD3E04C12B695DE497D48BCC268D50CB0BED793B8E6937E8"
                                 & "D533AFD568521F1C9377A3804D38E785674D7CE868D289938E33DDA6EDC7"
                                 & "6D25B15FCB38852B7803CFE62F08D9FBD070957C4E6F134973964C9DC009"
                                 & "985C8501E7D8F72E7EC285D5289FDD07F64D62ACAA9737B039EFA7A9D1D1"
                                 & "75577C6BCF9DDDCF692877AF38E75263BEBE2453155BE61F0723C274388A"
                                 & "532ABE29DD7023E327085F4C9DDA41839B7B3357AB9D";
   KAT_Msg : constant String := "48656C6C6F20776F726C64";
   KAT_Sig : constant String := "1AA69CB5ED35204534F25F40A17EB0D767F8981F5E7CEC46D3BF3252BFC7"
                                 & "8E09D02EF0C82DA6DDE973611C849472890106158CB15FFA6CA891615E88"
                                 & "8EFA0D2D8A121B75CA440228AD32991BE34249620F158FFD6F74D7B03BF9"
                                 & "19218CE259B500808EC157EAD67B56B79E9E6607EAFB9227B8A30ADBEC08"
                                 & "7D35BC1AEC2F1A0C4DD126DFCFB9FBF0BD74FB1E092495FA994AB5A7CD13"
                                 & "33281AAFE834694A6DC11E889C762B5645638E172DFAB3060031EBCDC1FD"
                                 & "455D5DE6050BF71B074A4DD34AF5EBF15487651F0F13E5D3CEE231B9B347"
                                 & "810BFC418196DF9D7231780C09171B9AAE732BEA27A1649D8C03220F417E"
                                 & "30A016B08CCB1D55C9337B4812E20E04523F5D29A760A01B3A80D7628552"
                                 & "1206481EE1E44DF09A76913BA54AE50C8EB973A3CED73950FBF39C4C0C12"
                                 & "62A216821A442072C10CC82839AC57B898411BE9E810F893272A2546FF7D"
                                 & "1D920F146210EFC2B4528BC98A099A398302D301FC1DEA31B3D8FF78246A"
                                 & "66F690EF536B68E02BD7EA23A5378930DDE7F1BEB51749896A7944E5A40E"
                                 & "6FBBB1F76C3FDA09E32E0A58062C24CAC7DDB8C1D2CBB352A81E336425C5"
                                 & "F551246DB45ECD0AB29DAC88CDEBF51C60BEBC2E27C974F56DA12C1FEC4F"
                                 & "5745850429B607F5ED7CD821F2C91FC2DDA8C2C8E8EC278D1B2A5BF50EC7"
                                 & "0C5623FC681B4D1DCCFF96B324CB53FF97470F9DE177C2006A89AF8F1860"
                                 & "3A6D4EA2625794695FE79CD30318A1E76307A4C2A353DB1E076AD9B609A2"
                                 & "489B94CB6DD821C3AF31046BB7A5D43D190E09FCE4969FE4E93C8393975E"
                                 & "64CB2D9C2294FC427EF5191C40937929B3B0E1B037E6B84CC0299D5AF2B5"
                                 & "410118BFD88EF6491AF6F21233390CA7A19F1576E6C5A10A673796905562"
                                 & "075047896E3A2379F64DFBBC12B9BFE64939C2D05EFBC5F6E4B5CA69CE1E"
                                 & "D4B7D25E8C835B0612B33E13ED7A8A7233B4B3D58EEAD0BC4C841ACB65A5"
                                 & "EC0ED45E2584C23C2A162392B5789C62358E4038864E20C10E10C67D940C"
                                 & "E78993178DBEB3DE1FEA1E50E7C29F4D7D938C3BFE50229EA040102F30D5"
                                 & "B3A64CB8E13420065D54A1AC50A77383BDFF3CAE2340EBF15A1557FDE897"
                                 & "007C1B67D04F19431CA00CB0F08DB87E90E166E0F4CE6FD69C6ECEF1B3F7"
                                 & "0D9EB601B57A7BF931057C2AFE2D3567B6BBEC7891C664713385122FDD78"
                                 & "9C1D5A8A9CFD491F407C16D0B0C5DFC53A6862208E264B981BF2DDBDD1D7"
                                 & "DB9729B5265C4C3868A947C982880BC55B786153B89EF3324067B35A928C"
                                 & "51236BCBE9F860AD9EEE5644478F894A9FE78D26A5A17D482612F1CB9983"
                                 & "B864E6FBA84591C0F73B7B27918819D2121D4AF640F533E2939D3DA0F0AA"
                                 & "6B9DF80837A80165AE8B7579715192EB0F6CCA78A43D8AD8D7ABB56D816E"
                                 & "3AF2DE59B88BFDCF6767ABFB043D3AE24223D05001953FAA292671C57ADE"
                                 & "1FE28988075AB8D14AC98363412BD694C40AE85B1F104AFCD0F25AA590F5"
                                 & "7BA4F5DFDF613BF8594E3F54BAADFDF50C0881AF2475590758A23B7EEE72"
                                 & "5513E4D1EA9F4630159C424A289F18A9879E5E173390F8E630F6EE2A6043"
                                 & "D82A1983DC97C7ACFEA3B0C03E27E865D810D012DAEEC28DC454F59334ED"
                                 & "F24627D435701D329FF5E68D19BBDCA5EF7D5E00204FA947D08F81CB6484"
                                 & "CABE60989D2F61FBE70940F7E4F449B3FCB103A89143D74B15D72E7913DC"
                                 & "E9193A0B9C5A7B2A97BDE6D7F396AE80B4B566F9F2E7345BC42CE3B00281"
                                 & "8E19F0F16416B850832CD02279EE8D58A381DEAAC09B1B4D4613F4D06680"
                                 & "5D2FAEA6716E015FE361C0526C6E4617A389FFDF930213C1DC0C4C905C31"
                                 & "06A7517DCE7ABEA7A9341132F8AD98DE3E42F6B75809FFF38F6EEAFB9739"
                                 & "8E79D50A5622338763C4E45A88DDDA7FB87AB7F5CEC61109FDC1C5D4A163"
                                 & "10275241FC34178028A49FD79581A05C3B6984EECD6CB9BD60A44DA72600"
                                 & "F8F2604A4FF4578126194FB2269C8E6E71447445E8E80BF8C6063DBBF29C"
                                 & "7DED58ABBC0D2EED347BF495B6A9CBE68585A594AA0E65834BFBCCCC3F6B"
                                 & "F42FE4EF42D86232C3FB1412DD0B5F8A0489958F5C3B883BF7851337A35B"
                                 & "13DD2B6517626FF2D1064CD189BEB402497DD6B8893D414DDE7D1D51018C"
                                 & "7A83766A2D8A29B80E8F428237732F7EE5BA878163F0AA8AF5B60533B4D4"
                                 & "621A38FDC54383ACB3325B5E876E21483EDDCC64C419596E656D1557BE31"
                                 & "B530EA66054F79D4F4A755F9EE33C84FED5D552EC5E2ECCD061CF4C4B5C3"
                                 & "C16A70A7BAECCCFC208D2430E78621C9AE5B0D080973B4E1DF0A1F5C0415"
                                 & "DB6D3C85F9EA9041E9A9ABDDE71D6776A522AA957F708B14A33EDA10EBBA"
                                 & "B93BB8EC2B7A04679F38EB44FC558EE698D3C6937E0E647DCE898D7599FE"
                                 & "F6DE32AE4D52ADC722443610B2126559756AA36F3C79696B99BE3D908F78"
                                 & "0FCBAEF33B215693634D63CE2A0777DFBBC899D2BE72EFDBAFBC10AEFB26"
                                 & "A1A63CDCFDA00235B34DB723C91624EE5F939024DFEDBA0863AD08F64876"
                                 & "7D41FC7FD6B317C51F4B1B87E21E07D488C9423581F9BBDAE43E4D32B37E"
                                 & "8283960524F9A601AB69F5CD7FB01C9A8A5C64FE863519A1E9F3426398F6"
                                 & "91A96E1748491B4E209FCA2AB29481A674621C797614BA16FBFDFD1A4184"
                                 & "E7F84667E720E6BCD9DEBEF32C2B9E891A6E3C0423158F539838D8413E9F"
                                 & "C707D5C65B23368B6EDC95D9C3F8E20BBB844499311614945606C1487EF4"
                                 & "015D1E260FA8239ABAA071BE572163132BDB06EF21E31BE0F9D4B6747134"
                                 & "E4842BEDCD3BF53B0D6F054693BC428E9A715D5A32A79E6A3CB8B81FAF2C"
                                 & "04087D8816752637A2FE11EACB38341E024848562A29D4585E4EE56552CE"
                                 & "9B1FAD43B965A37BFF8558921790EF0F4AC55BCAC4327D1783F5E1E79BF0"
                                 & "1E96934BB4A8F5DD06C83BB70B2377189D622A106100F0CBDD38E34C0565"
                                 & "900C616561161B3261859133F83893FEB22B0BAFC82CF4F0DBAFDE0648E2"
                                 & "F86260E6E747034E5CB3ECE98087FBF74179C6306F0C460B5D609B9B3A66"
                                 & "761472EE0B9DABB5DFA872D5C6BC9B33461A27B5427BD8833F874F479ECC"
                                 & "5F0A20304B9A75AACC82420A87AF6469DAAEF53391AE8A25468E717DC47F"
                                 & "464FCE45A31147C0C4E12AC2F834567E4005B0827D13B3EC80CD8B7A9074"
                                 & "36E6624C6C8AC6A80ADD35CFA1A28872FB65CB3FA46894D116A052F19B5F"
                                 & "E20C7EAD10BD24D27AD2B5683F299D1193EC6D9FF3379F3B3E39CB999183"
                                 & "1F194AF2041085508DA4DCB7B8785CBDC4E04CF4D826D1EF4A11036E4C58"
                                 & "03C3AAA7669B4DD3BC12FF888984E9BBDACE0E772AB59332B47300334757"
                                 & "677578808E90929697A9CECFD6ED1B303D4250738A97A0AABAC6D91E283A"
                                 & "4B696F7181828493AEC8CDCFE1EAECFC0227484957595BADBCBFC8FA0000"
                                 & "00000000000000000000000000000000121F323E";

   procedure Add_Tests (Suite : in Util.Tests.Access_Test_Suite) is
   begin
      Caller.Add_Test (Suite, "Test Util.Encoders.MLDSA sizes",
                       Test_Sizes'Access);
      Caller.Add_Test (Suite, "Test Util.Encoders.MLDSA KeyGen known-answer vector",
                       Test_KeyGen_KAT'Access);
      Caller.Add_Test (Suite, "Test Util.Encoders.MLDSA Sign known-answer vector",
                       Test_Sign_KAT'Access);
      Caller.Add_Test (Suite, "Test Util.Encoders.MLDSA Verify known-answer vector",
                       Test_Verify_KAT'Access);
      Caller.Add_Test (Suite, "Test Util.Encoders.MLDSA Verify rejection",
                       Test_Verify_Reject'Access);
      Caller.Add_Test (Suite, "Test Util.Encoders.MLDSA random key roundtrip",
                       Test_Random_Roundtrip'Access);
   end Add_Tests;

   --  ------------------------------
   --  Test the sizes of the ML-DSA parameter sets (FIPS 204, Table 2).
   --  ------------------------------
   procedure Test_Sizes (T : in out Test) is
   begin
      T.Assert (Public_Key_Size (ML_DSA_44) = 1312, "pk size ML-DSA-44");
      T.Assert (Private_Key_Size (ML_DSA_44) = 2560, "sk size ML-DSA-44");
      T.Assert (Signature_Size (ML_DSA_44) = 2420, "sig size ML-DSA-44");
      T.Assert (Public_Key_Size (ML_DSA_65) = 1952, "pk size ML-DSA-65");
      T.Assert (Private_Key_Size (ML_DSA_65) = 4032, "sk size ML-DSA-65");
      T.Assert (Signature_Size (ML_DSA_65) = 3309, "sig size ML-DSA-65");
      T.Assert (Public_Key_Size (ML_DSA_87) = 2592, "pk size ML-DSA-87");
      T.Assert (Private_Key_Size (ML_DSA_87) = 4896, "sk size ML-DSA-87");
      T.Assert (Signature_Size (ML_DSA_87) = 4627, "sig size ML-DSA-87");
      T.Assert (Public_Key'Length = 1312, "Public_Key subtype length");
      T.Assert (Signature'Length = 2420, "Signature subtype length");
      declare
         Key : Private_Key;
      begin
         T.Assert (Key.Secret'Length = 2560, "Private_Key secret length");
      end;
   end Test_Sizes;

   --  ------------------------------
   --  Test the KeyGen known-answer vector: the 32-byte seed expands to the
   --  expected 1312-byte public key.
   --  ------------------------------
   procedure Test_KeyGen_KAT (T : in out Test) is
      Seed : constant Ada.Streams.Stream_Element_Array := Hex_Dec.Decode_Binary (KAT_Seed);
      Key  : Private_Key;
   begin
      T.Assert (KAT_Seed'Length = 2 * Seed_Size, "KAT seed length");
      Create_Private_Key (Seed, Key);
      T.Assert (Key.Secret'Length = Private_Key_Size (ML_DSA_44), "secret key length");
      declare
         Pk : constant Public_Key := Get_Public_Key (Key);
      begin
         T.Assert (Pk'Length = Public_Key_Size (ML_DSA_44), "public key length");
         Util.Tests.Assert_Equals (T, KAT_Pk, Hex_Enc.Encode_Binary (Pk),
                                   "KeyGen public key does not match the KAT");
      end;
   end Test_KeyGen_KAT;

   --  ------------------------------
   --  Test the deterministic Sign known-answer vector (rnd = 0).
   --  ------------------------------
   procedure Test_Sign_KAT (T : in out Test) is
      Seed : constant Ada.Streams.Stream_Element_Array := Hex_Dec.Decode_Binary (KAT_Seed);
      Msg  : constant Ada.Streams.Stream_Element_Array := Hex_Dec.Decode_Binary (KAT_Msg);
      Key  : Private_Key;
      Sig  : Signature;
   begin
      Create_Private_Key (Seed, Key);
      Sig := Sign (Key, Msg);
      T.Assert (Sig'Length = Signature_Size (ML_DSA_44), "signature length");
      Util.Tests.Assert_Equals (T, KAT_Sig, Hex_Enc.Encode_Binary (Sig),
                                "Sign does not match the KAT signature");
   end Test_Sign_KAT;

   --  ------------------------------
   --  Test that the known-answer signature verifies with the known-answer
   --  public key.
   --  ------------------------------
   procedure Test_Verify_KAT (T : in out Test) is
      Pk  : constant Public_Key := Hex_Dec.Decode_Binary (KAT_Pk);
      Msg : constant Ada.Streams.Stream_Element_Array := Hex_Dec.Decode_Binary (KAT_Msg);
      Sig : constant Ada.Streams.Stream_Element_Array := Hex_Dec.Decode_Binary (KAT_Sig);
   begin
      T.Assert (Verify (Pk, Msg, Sig), "KAT signature not verified");

      --  The public key derived from the seed key also verifies the signature.
      declare
         Seed : constant Ada.Streams.Stream_Element_Array := Hex_Dec.Decode_Binary (KAT_Seed);
         Key  : Private_Key;
      begin
         Create_Private_Key (Seed, Key);
         T.Assert (Verify (Get_Public_Key (Key), Msg, Sig),
                   "KAT signature not verified with the derived public key");
      end;
   end Test_Verify_KAT;

   --  ------------------------------
   --  Test that modified signatures, messages, public keys and truncated
   --  signatures are rejected.
   --  ------------------------------
   procedure Test_Verify_Reject (T : in out Test) is
      Pk  : constant Public_Key := Hex_Dec.Decode_Binary (KAT_Pk);
      Msg : constant Ada.Streams.Stream_Element_Array := Hex_Dec.Decode_Binary (KAT_Msg);
      Sig : constant Ada.Streams.Stream_Element_Array := Hex_Dec.Decode_Binary (KAT_Sig);
   begin
      T.Assert (Verify (Pk, Msg, Sig), "KAT signature not verified");

      --  Flip a bit of the challenge seed c~.
      declare
         Bad : Ada.Streams.Stream_Element_Array := Sig;
      begin
         Bad (1) := Bad (1) xor 16#01#;
         T.Assert (not Verify (Pk, Msg, Bad), "Modified c~ accepted");
      end;

      --  Flip a bit of the packed z vector.
      declare
         Bad : Ada.Streams.Stream_Element_Array := Sig;
      begin
         Bad (100) := Bad (100) xor 16#80#;
         T.Assert (not Verify (Pk, Msg, Bad), "Modified z accepted");
      end;

      --  Flip a bit of the hint encoding.
      declare
         Bad : Ada.Streams.Stream_Element_Array := Sig;
      begin
         Bad (Bad'Last) := Bad (Bad'Last) xor 16#01#;
         T.Assert (not Verify (Pk, Msg, Bad), "Modified hint accepted");
      end;

      --  Modify the message.
      declare
         Bad_Msg : Ada.Streams.Stream_Element_Array := Msg;
      begin
         Bad_Msg (Bad_Msg'First) := Bad_Msg (Bad_Msg'First) xor 16#01#;
         T.Assert (not Verify (Pk, Bad_Msg, Sig), "Modified message accepted");
      end;

      --  Verify with another public key.
      declare
         Seed2 : constant Ada.Streams.Stream_Element_Array (1 .. Seed_Size) := [others => 16#2B#];
         Key2  : Private_Key;
      begin
         Create_Private_Key (Seed2, Key2);
         T.Assert (not Verify (Get_Public_Key (Key2), Msg, Sig),
                   "KAT signature verified with another public key");
      end;

      --  A truncated signature is rejected.
      T.Assert (not Verify (Pk, Msg, Sig (1 .. 100)), "Truncated signature accepted");
   end Test_Verify_Reject;

   --  ------------------------------
   --  Test the key generation from a random generator, the deterministic
   --  signature and a sign/verify roundtrip.
   --  ------------------------------
   procedure Test_Random_Roundtrip (T : in out Test) is
      Rand : Util.Encoders.Random.Pseudo.Pseudo_Generator;
      Key1 : Private_Key;
      Key2 : Private_Key;
      Msg  : constant Ada.Streams.Stream_Element_Array := Hex_Dec.Decode_Binary (KAT_Msg);
   begin
      Create_Private_Key (Rand, Key1);
      Create_Private_Key (Rand, Key2);
      T.Assert (Key1.Secret /= Key2.Secret, "Two created private keys are identical");

      declare
         Pk : constant Public_Key := Get_Public_Key (Key1);
         S  : constant Signature := Sign (Key1, Msg);
      begin
         T.Assert (Verify (Pk, Msg, S), "Roundtrip signature not verified");
         --  Sign is deterministic (rnd = 0).
         T.Assert (Sign (Key1, Msg) = S, "Sign is not deterministic");
         --  Another message is rejected.
         declare
            Msg2 : Ada.Streams.Stream_Element_Array := Msg;
         begin
            Msg2 (Msg2'Last) := Msg2 (Msg2'Last) xor 16#01#;
            T.Assert (not Verify (Pk, Msg2, S), "Modified message accepted");
         end;
         --  Another key is rejected.
         T.Assert (not Verify (Get_Public_Key (Key2), Msg, S),
                   "Signature verified with another key");
      end;
   end Test_Random_Roundtrip;

end Util.Encoders.MLDSA.Tests;
