-----------------------------------------------------------------------
--  util-encoders-sha3-tests - SHA3/SHAKE function tests
--  Copyright (C) 2026 Stephane Carrez
--  Written by Stephane Carrez (Stephane.Carrez@gmail.com)
--  SPDX-License-Identifier: Apache-2.0
-----------------------------------------------------------------------

with Ada.Streams;
with Util.Test_Caller;

package body Util.Encoders.SHA3.Tests is

   package Caller is new Util.Test_Caller (Test, "Encoders.SHA3");

   Hex_Enc : constant Util.Encoders.Encoder := Util.Encoders.Create ("hex");

   function Make_Message (Len : Positive; Mul, Add : Natural) return Stream_Element_Array;

   procedure Check_Hash (T      : in out Test;
                         Algo   : in Algorithm;
                         Data   : in Ada.Streams.Stream_Element_Array;
                         Expect : in String);

   procedure Check_Hash (T      : in out Test;
                         Algo   : in Algorithm;
                         Data   : in String;
                         Expect : in String);

   --  ==================== Known-answer vectors (FIPS 202 / NIST) ====================

   --  SHA3_224 of the empty message
   V_SHA3_224_EMPTY : constant String :=
     "6B4E03423667DBB73B6E15454F0EB1ABD4597F9A1B078E3F5B5A6BC7";

   --  SHA3_224 of "abc"
   V_SHA3_224_ABC : constant String :=
     "E642824C3F8CF24AD09234EE7D3C766FC9A3A5168D0C94AD73B46FDF";

   --  SHA3_224 of a 135-byte message (rate - 1)
   V_SHA3_224_R135 : constant String :=
     "4469AE972565156938AAB294D303C765B3CF06E7AA787E3F5A3A8E2E";

   --  SHA3_224 of a 136-byte message (rate)
   V_SHA3_224_R136 : constant String :=
     "45EA14D839DDF00704CC5C32C8D77A11D5234062F3ED0D9161608607";

   --  SHA3_224 of a 168-byte message (SHAKE-128 rate)
   V_SHA3_224_R168 : constant String :=
     "664423CCE9DD15538D4183AE84DF7FAB74B4A64896A81DFC55D9675C";

   --  SHA3_256 of the empty message
   V_SHA3_256_EMPTY : constant String :=
     "A7FFC6F8BF1ED76651C14756A061D662F580FF4DE43B49FA82D80A4B80F8434A";

   --  SHA3_256 of "abc"
   V_SHA3_256_ABC : constant String :=
     "3A985DA74FE225B2045C172D6BD390BD855F086E3E9D525B46BFE24511431532";

   --  SHA3_256 of a 135-byte message (rate - 1)
   V_SHA3_256_R135 : constant String :=
     "87415687EA3625A5B5E687C95E1D64BA9D2788B93CE76D5602D465BDC1CC9E6D";

   --  SHA3_256 of a 136-byte message (rate)
   V_SHA3_256_R136 : constant String :=
     "5F1CE76F06E9C1D28E99F3ECE123D0E4497671076E78B4CEB51A046F3F1A71A0";

   --  SHA3_256 of a 168-byte message (SHAKE-128 rate)
   V_SHA3_256_R168 : constant String :=
     "420855C48B3FD2830EC934744493A00A6CD1B18BAB44230D7E34963976E2E810";

   --  SHA3_384 of the empty message
   V_SHA3_384_EMPTY : constant String :=
     "0C63A75B845E4F7D01107D852E4C2485C51A50AAAA94FC61995E71BBEE983A2A" &
     "C3713831264ADB47FB6BD1E058D5F004";

   --  SHA3_384 of "abc"
   V_SHA3_384_ABC : constant String :=
     "EC01498288516FC926459F58E2C6AD8DF9B473CB0FC08C2596DA7CF0E49BE4B2" &
     "98D88CEA927AC7F539F1EDF228376D25";

   --  SHA3_384 of a 135-byte message (rate - 1)
   V_SHA3_384_R135 : constant String :=
     "C1CCAF09C758B0CC4DF614A9DB13ACDCA83120F69C7E1956F29815F326FF638D" &
     "140B0C817B29FF8356849DBA2B8A6DDD";

   --  SHA3_384 of a 136-byte message (rate)
   V_SHA3_384_R136 : constant String :=
     "01E47DEF4D879CF4D31C93993FB91D381BF7023C73E14BB46FFE16025D7A78D3" &
     "EFE70DB97CCE258506A95737F7D6829B";

   --  SHA3_384 of a 168-byte message (SHAKE-128 rate)
   V_SHA3_384_R168 : constant String :=
     "71232C0F4CC40E7B8180E9C7C22EE0C78C3D765373AC6B86F23978BD054B94F1" &
     "C1C995D4D1A6A3A20DFAB60BF36D51C4";

   --  SHA3_512 of the empty message
   V_SHA3_512_EMPTY : constant String :=
     "A69F73CCA23A9AC5C8B567DC185A756E97C982164FE25859E0D1DCC1475C80A6" &
     "15B2123AF1F5F94C11E3E9402C3AC558F500199D95B6D3E301758586281DCD26";

   --  SHA3_512 of "abc"
   V_SHA3_512_ABC : constant String :=
     "B751850B1A57168A5693CD924B6B096E08F621827444F70D884F5D0240D2712E" &
     "10E116E9192AF3C91A7EC57647E3934057340B4CF408D5A56592F8274EEC53F0";

   --  SHA3_512 of a 135-byte message (rate - 1)
   V_SHA3_512_R135 : constant String :=
     "0DF8C3FD5F0376BD2D7EC8B9B2138E2A78080C95F3DC2B71F4F0D63B9FB33AF3" &
     "484362212CECA621037FD88AEBFB4619D20A099039391598A1694A6F67A56DF4";

   --  SHA3_512 of a 136-byte message (rate)
   V_SHA3_512_R136 : constant String :=
     "62BCEE8F4BC083ED94AEA73954B667CD24837284FD8DFCA06A216DEFD2911E66" &
     "C713F60089D98AA9C3D90B1C99396FEBA7A0C1CDDEC10AE4603BDFDE0206273E";

   --  SHA3_512 of a 168-byte message (SHAKE-128 rate)
   V_SHA3_512_R168 : constant String :=
     "D9522543FDD0A0C2E8D5793ACAF009586CB103A97E8777D2A453492FD064C035" &
     "E4C1998E9E1AF1E317D7CF92262C5B6117D55F362367BD7F266143694F27AB1F";

   --  SHA3-256 of a 1000-byte message
   V_SHA3_256_LONG : constant String :=
     "BD8B4D76041E0135E53FAB1AAF425C7B1C129D8878FFB64CC31230CCAFD7DC7C";

   --  SHA3-512 of a 1000-byte message
   V_SHA3_512_LONG : constant String :=
     "3D71681B54B99F11DDEB233B0A41B65896F7B30DDA9E83D52864A4E818A09408" &
     "E2F306028ABE973298F96EE081A06E5AC8156CD7B856F0EB28270E1CA37BD0C6";

   --  SHAKE_128 of the empty message, 32 bytes
   V_SHAKE_128_EMPTY_32 : constant String :=
     "7F9C2BA4E88F827D616045507605853ED73B8093F6EFBC88EB1A6EACFA66EF26";

   --  SHAKE_128 of the empty message, 64 bytes
   V_SHAKE_128_EMPTY_64 : constant String :=
     "7F9C2BA4E88F827D616045507605853ED73B8093F6EFBC88EB1A6EACFA66EF26" &
     "3CB1EEA988004B93103CFB0AEEFD2A686E01FA4A58E8A3639CA8A1E3F9AE57E2";

   --  SHAKE_128 of "abc", 32 bytes
   V_SHAKE_128_ABC_32 : constant String :=
     "5881092DD818BF5CF8A3DDB793FBCBA74097D5C526A6D35F97B83351940F2CC8";

   --  SHAKE_128 of "abc", 64 bytes
   V_SHAKE_128_ABC_64 : constant String :=
     "5881092DD818BF5CF8A3DDB793FBCBA74097D5C526A6D35F97B83351940F2CC8" &
     "44C50AF32ACD3F2CDD066568706F509BC1BDDE58295DAE3F891A9A0FCA578378";

   --  SHAKE_256 of the empty message, 32 bytes
   V_SHAKE_256_EMPTY_32 : constant String :=
     "46B9DD2B0BA88D13233B3FEB743EEB243FCD52EA62B81B82B50C27646ED5762F";

   --  SHAKE_256 of the empty message, 64 bytes
   V_SHAKE_256_EMPTY_64 : constant String :=
     "46B9DD2B0BA88D13233B3FEB743EEB243FCD52EA62B81B82B50C27646ED5762F" &
     "D75DC4DDD8C0F200CB05019D67B592F6FC821C49479AB48640292EACB3B7C4BE";

   --  SHAKE_256 of "abc", 32 bytes
   V_SHAKE_256_ABC_32 : constant String :=
     "483366601360A8771C6863080CC4114D8DB44530F8F1E1EE4F94EA37E78B5739";

   --  SHAKE_256 of "abc", 64 bytes
   V_SHAKE_256_ABC_64 : constant String :=
     "483366601360A8771C6863080CC4114D8DB44530F8F1E1EE4F94EA37E78B5739" &
     "D5A15BEF186A5386C75744C0527E1FAA9F8726E462A12A4FEB06BD8801E751E4";

   --  SHAKE-128 of a 1000-byte message, 32 bytes
   V_SHAKE_128_LONG_32 : constant String :=
     "E666E4224E1A10753E9267E04C93764C4380BAAD17313529724720D9FCA679AF";

   --  SHAKE-256 of a 1000-byte message, 64 bytes
   V_SHAKE_256_LONG_64 : constant String :=
     "980BF59987A720E516297296F92A27BBA960E48A40BD01A0415B2E5DEE26313D" &
     "0A3F3CE47ABE9E0F73CF74DC4FE68A5D51259BDA988FA50FE68735DCDA7EDC52";

   --  SHAKE-128 of a 168-byte message (rate), 32 bytes
   V_SHAKE_128_R168_32 : constant String :=
     "07F4E2D2E25A3EE3C25D334D8B3B219B1047CB7707C224F59A9E3A4616FC3F37";

   --  SHAKE-128 of a 136-byte message, 64 bytes
   V_SHAKE_128_R136_64 : constant String :=
     "D181749A84B0926D73C59708110BD320021671CD3CE6CC2F5E1F39B4856F8DFF" &
     "BBC79BA24D883F3FFFE6962AF0AD41AC672F42D2E7BF38780A14C1E4DA1777BA";

   --  SHAKE-256 of a 136-byte message (rate), 32 bytes
   V_SHAKE_256_R136_32 : constant String :=
     "34DB8B27A456C8CCBCD86CF3505BE58DC709B28F3FC40727D052D1F487DED7A5";

   --  SHAKE-256 of a 135-byte message (rate - 1), 64 bytes
   V_SHAKE_256_R135_64 : constant String :=
     "3476B9C037BB5BEAF443891F99C739362D99E7F19AD2E2ED7CAC710220D2FA96" &
     "527419B12FE7808F37B58C3B8D7B9E2B330835DE890E3319F3D85A62FF4BD277";

   --  SHAKE-128 of "abc", 200 bytes (several blocks)
   V_SHAKE_128_ABC_200 : constant String :=
     "5881092DD818BF5CF8A3DDB793FBCBA74097D5C526A6D35F97B83351940F2CC8" &
     "44C50AF32ACD3F2CDD066568706F509BC1BDDE58295DAE3F891A9A0FCA578378" &
     "9A41F8611214CE612394DF286A62D1A2252AA94DB9C538956C717DC2BED4F232" &
     "A0294C857C730AA16067AC1062F1201FB0D377CFB9CDE4C63599B27F3462BBA4" &
     "A0ED296C801F9FF7F57302BB3076EE145F97A32AE68E76AB66C48D51675BD49A" &
     "CC29082F5647584E6AA01B3F5AF057805F973FF8ECB8B226AC32ADA6F01C1FCD" &
     "4818CB006AA5B4CD";

   --  SHAKE-256 of the empty message, 500 bytes (several blocks)
   V_SHAKE_256_EMPTY_500 : constant String :=
     "46B9DD2B0BA88D13233B3FEB743EEB243FCD52EA62B81B82B50C27646ED5762F" &
     "D75DC4DDD8C0F200CB05019D67B592F6FC821C49479AB48640292EACB3B7C4BE" &
     "141E96616FB13957692CC7EDD0B45AE3DC07223C8E92937BEF84BC0EAB862853" &
     "349EC75546F58FB7C2775C38462C5010D846C185C15111E595522A6BCD16CF86" &
     "F3D122109E3B1FDD943B6AEC468A2D621A7C06C6A957C62B54DAFC3BE87567D6" &
     "77231395F6147293B68CEAB7A9E0C58D864E8EFDE4E1B9A46CBE854713672F5C" &
     "AAAE314ED9083DAB4B099F8E300F01B8650F1F4B1D8FCF3F3CB53FB8E9EB2EA2" &
     "03BDC970F50AE55428A91F7F53AC266B28419C3778A15FD248D339EDE785FB7F" &
     "5A1AAA96D313EACC890936C173CDCD0FAB882C45755FEB3AED96D477FF96390B" &
     "F9A66D1368B208E21F7C10D04A3DBD4E360633E5DB4B602601C14CEA737DB3DC" &
     "F722632CC77851CBDDE2AAF0A33A07B373445DF490CC8FC1E4160FF118378F11" &
     "F0477DE055A81A9EDA57A4A2CFB0C83929D310912F729EC6CFA36C6AC6A75837" &
     "143045D791CC85EFF5B21932F23861BCF23A52B5DA67EAF7BAAE0F5FB1369DB7" &
     "8F3AC45F8C4AC5671D85735CDDDB09D2B1E34A1FC066FF4A162CB263D6541274" &
     "AE2FCC865F618ABE27C124CD8B074CCD516301B91875824D09958F341EF274BD" &
     "AB0BAE316339894304E35877B0C28A9B1FD166C7";

   --  ------------------------------
   --  Build a message of <b>Len</b> bytes with Data (I) = ((I - 1) * Mul + Add) mod 256.
   --  ------------------------------
   function Make_Message (Len : Positive; Mul, Add : Natural) return Stream_Element_Array is
      Data : Stream_Element_Array (1 .. Stream_Element_Offset (Len));
   begin
      for I in Data'Range loop
         Data (I) := Stream_Element'Val ((Natural (I - 1) * Mul + Add) mod 256);
      end loop;
      return Data;
   end Make_Message;

   --  ------------------------------
   --  Compute the one-shot hash of the data and check the hexadecimal digest.
   --  ------------------------------
   procedure Check_Hash (T      : in out Test;
                         Algo   : in Algorithm;
                         Data   : in Stream_Element_Array;
                         Expect : in String) is
      Result : Stream_Element_Array (1 .. Stream_Element_Offset (Expect'Length / 2));
   begin
      Hash (Algo, Data, Result);
      Util.Tests.Assert_Equals (T, Expect, Hex_Enc.Encode_Binary (Result),
                                "Invalid digest for " & Algorithm'Image (Algo));
   end Check_Hash;

   --  ------------------------------
   --  Compute the one-shot hash of the string and check the hexadecimal digest.
   --  ------------------------------
   procedure Check_Hash (T      : in out Test;
                         Algo   : in Algorithm;
                         Data   : in String;
                         Expect : in String) is
      Result : Stream_Element_Array (1 .. Stream_Element_Offset (Expect'Length / 2));
   begin
      Hash (Algo, Data, Result);
      Util.Tests.Assert_Equals (T, Expect, Hex_Enc.Encode_Binary (Result),
                                "Invalid digest for " & Algorithm'Image (Algo));
   end Check_Hash;

   procedure Add_Tests (Suite : in Util.Tests.Access_Test_Suite) is
   begin
      Caller.Add_Test (Suite, "Test Util.Encoders.SHA3 Rate/Digest_Size/Is_XOF",
                       Test_Algorithm_Info'Access);
      Caller.Add_Test (Suite, "Test Util.Encoders.SHA3 SHA3 known-answer vectors",
                       Test_SHA3_Vectors'Access);
      Caller.Add_Test (Suite, "Test Util.Encoders.SHA3 SHAKE known-answer vectors",
                       Test_SHAKE_Vectors'Access);
      Caller.Add_Test (Suite, "Test Util.Encoders.SHA3 padding edge cases",
                       Test_Padding_Edges'Access);
      Caller.Add_Test (Suite, "Test Util.Encoders.SHA3 SHAKE long output",
                       Test_SHAKE_Long_Output'Access);
      Caller.Add_Test (Suite, "Test Util.Encoders.SHA3 incremental Update",
                       Test_Incremental'Access);
      Caller.Add_Test (Suite, "Test Util.Encoders.SHA3 streaming Squeeze",
                       Test_Streaming_Squeeze'Access);
   end Add_Tests;

   --  ------------------------------
   --  Test the Rate, Digest_Size and Is_XOF functions.
   --  ------------------------------
   procedure Test_Algorithm_Info (T : in out Test) is
   begin
      T.Assert (Rate (SHA3_224) = 144 and then Rate (SHA3_256) = 136
                and then Rate (SHA3_384) = 104 and then Rate (SHA3_512) = 72
                and then Rate (SHAKE_128) = 168 and then Rate (SHAKE_256) = 136,
                "Invalid sponge rate");
      T.Assert (Digest_Size (SHA3_224) = 28 and then Digest_Size (SHA3_256) = 32
                and then Digest_Size (SHA3_384) = 48 and then Digest_Size (SHA3_512) = 64
                and then Digest_Size (SHAKE_128) = 0 and then Digest_Size (SHAKE_256) = 0,
                "Invalid digest size");
      T.Assert (Is_XOF (SHAKE_128) and then Is_XOF (SHAKE_256)
                and then not Is_XOF (SHA3_224) and then not Is_XOF (SHA3_256)
                and then not Is_XOF (SHA3_384) and then not Is_XOF (SHA3_512),
                "Invalid Is_XOF result");
   end Test_Algorithm_Info;

   --  ------------------------------
   --  Test the FIPS 202 SHA3 known-answer vectors.
   --  ------------------------------
   procedure Test_SHA3_Vectors (T : in out Test) is
   begin
      Check_Hash (T, SHA3_224, "", V_SHA3_224_EMPTY);
      Check_Hash (T, SHA3_224, "abc", V_SHA3_224_ABC);
      Check_Hash (T, SHA3_256, "", V_SHA3_256_EMPTY);
      Check_Hash (T, SHA3_256, "abc", V_SHA3_256_ABC);
      Check_Hash (T, SHA3_384, "", V_SHA3_384_EMPTY);
      Check_Hash (T, SHA3_384, "abc", V_SHA3_384_ABC);
      Check_Hash (T, SHA3_512, "", V_SHA3_512_EMPTY);
      Check_Hash (T, SHA3_512, "abc", V_SHA3_512_ABC);

      --  A 1000-byte message spans several sponge blocks.
      Check_Hash (T, SHA3_256, Make_Message (1000, 7, 3), V_SHA3_256_LONG);
      Check_Hash (T, SHA3_512, Make_Message (1000, 7, 3), V_SHA3_512_LONG);
   end Test_SHA3_Vectors;

   --  ------------------------------
   --  Test the SHAKE known-answer vectors.
   --  ------------------------------
   procedure Test_SHAKE_Vectors (T : in out Test) is
   begin
      Check_Hash (T, SHAKE_128, "", V_SHAKE_128_EMPTY_32);
      Check_Hash (T, SHAKE_128, "", V_SHAKE_128_EMPTY_64);
      Check_Hash (T, SHAKE_128, "abc", V_SHAKE_128_ABC_32);
      Check_Hash (T, SHAKE_128, "abc", V_SHAKE_128_ABC_64);
      Check_Hash (T, SHAKE_256, "", V_SHAKE_256_EMPTY_32);
      Check_Hash (T, SHAKE_256, "", V_SHAKE_256_EMPTY_64);
      Check_Hash (T, SHAKE_256, "abc", V_SHAKE_256_ABC_32);
      Check_Hash (T, SHAKE_256, "abc", V_SHAKE_256_ABC_64);

      --  Multi-block message.
      Check_Hash (T, SHAKE_128, Make_Message (1000, 7, 3), V_SHAKE_128_LONG_32);
      Check_Hash (T, SHAKE_256, Make_Message (1000, 7, 3), V_SHAKE_256_LONG_64);
   end Test_SHAKE_Vectors;

   --  ------------------------------
   --  Test the padding edge cases: a message whose length is equal to the rate
   --  or to the rate - 1 (the padding bytes share the same block).
   --  ------------------------------
   procedure Test_Padding_Edges (T : in out Test) is
   begin
      Check_Hash (T, SHA3_224, Make_Message (135, 11, 7), V_SHA3_224_R135);
      Check_Hash (T, SHA3_224, Make_Message (136, 5, 1), V_SHA3_224_R136);
      Check_Hash (T, SHA3_224, Make_Message (168, 3, 2), V_SHA3_224_R168);
      Check_Hash (T, SHA3_256, Make_Message (135, 11, 7), V_SHA3_256_R135);
      Check_Hash (T, SHA3_256, Make_Message (136, 5, 1), V_SHA3_256_R136);
      Check_Hash (T, SHA3_256, Make_Message (168, 3, 2), V_SHA3_256_R168);
      Check_Hash (T, SHA3_384, Make_Message (135, 11, 7), V_SHA3_384_R135);
      Check_Hash (T, SHA3_384, Make_Message (136, 5, 1), V_SHA3_384_R136);
      Check_Hash (T, SHA3_384, Make_Message (168, 3, 2), V_SHA3_384_R168);
      Check_Hash (T, SHA3_512, Make_Message (135, 11, 7), V_SHA3_512_R135);
      Check_Hash (T, SHA3_512, Make_Message (136, 5, 1), V_SHA3_512_R136);
      Check_Hash (T, SHA3_512, Make_Message (168, 3, 2), V_SHA3_512_R168);
      Check_Hash (T, SHAKE_128, Make_Message (168, 3, 2), V_SHAKE_128_R168_32);
      Check_Hash (T, SHAKE_128, Make_Message (136, 5, 1), V_SHAKE_128_R136_64);
      Check_Hash (T, SHAKE_256, Make_Message (136, 5, 1), V_SHAKE_256_R136_32);
      Check_Hash (T, SHAKE_256, Make_Message (135, 11, 7), V_SHAKE_256_R135_64);
   end Test_Padding_Edges;

   --  ------------------------------
   --  Test SHAKE long outputs that require several squeeze blocks.
   --  ------------------------------
   procedure Test_SHAKE_Long_Output (T : in out Test) is
   begin
      Check_Hash (T, SHAKE_128, "abc", V_SHAKE_128_ABC_200);
      Check_Hash (T, SHAKE_256, "", V_SHAKE_256_EMPTY_500);
   end Test_SHAKE_Long_Output;

   --  ------------------------------
   --  Test incremental Update calls with odd chunk sizes.
   --  ------------------------------
   procedure Test_Incremental (T : in out Test) is
      Data   : constant Stream_Element_Array := Make_Message (1000, 7, 3);
      Chunks : constant array (0 .. 5) of Natural := [1, 7, 64, 135, 168, 3];
      Ref    : Stream_Element_Array (1 .. 32);
      Result : Stream_Element_Array (1 .. 32);
      C      : Context (SHA3_256);
      K      : Natural := 0;
      Pos    : Stream_Element_Offset := Data'First;
   begin
      Hash (SHA3_256, Data, Ref);
      while Pos <= Data'Last loop
         declare
            N : constant Natural := Natural'Min (Chunks (K mod Chunks'Length),
                                                 Natural (Data'Last - Pos + 1));
         begin
            Update (C, Data (Pos .. Pos + Stream_Element_Offset (N) - 1));
            Pos := Pos + Stream_Element_Offset (N);
            K   := K + 1;
         end;
      end loop;
      Finish (C, Result);
      T.Assert (Result = Ref, "Incremental SHA3-256 differs from one-shot");

      --  The context is reset by Finish: reuse it to hash a new message.
      Update (C, "abc");
      Finish (C, Result);
      Util.Tests.Assert_Equals (T, V_SHA3_256_ABC, Hex_Enc.Encode_Binary (Result),
                                "SHA3-256 context reuse after Finish");

      --  Same with a SHAKE XOF: incremental absorb then squeeze.
      declare
         C2   : Context (SHAKE_256);
         Ref2 : Stream_Element_Array (1 .. 64);
         Res2 : Stream_Element_Array (1 .. 64);
         K2   : Natural := 0;
         Pos2 : Stream_Element_Offset := Data'First;
      begin
         Hash (SHAKE_256, Data, Ref2);
         while Pos2 <= Data'Last loop
            declare
               N : constant Natural := Natural'Min (Chunks (K2 mod Chunks'Length),
                                                    Natural (Data'Last - Pos2 + 1));
            begin
               Update (C2, Data (Pos2 .. Pos2 + Stream_Element_Offset (N) - 1));
               Pos2 := Pos2 + Stream_Element_Offset (N);
               K2   := K2 + 1;
            end;
         end loop;
         C2.Finish;
         C2.Squeeze (Res2);
         T.Assert (Res2 = Ref2, "Incremental SHAKE-256 differs from one-shot");
      end;
   end Test_Incremental;

   --  ------------------------------
   --  Test extracting the SHAKE output with several Squeeze calls.
   --  ------------------------------
   procedure Test_Streaming_Squeeze (T : in out Test) is
      C      : Context (SHAKE_128);
      Ref    : Stream_Element_Array (1 .. 1000);
      Result : Stream_Element_Array (1 .. 1000) := [others => 0];
      Chunks : constant array (0 .. 3) of Natural := [1, 13, 168, 500];
      K      : Natural := 0;
      Pos    : Stream_Element_Offset := 1;
   begin
      Hash (SHAKE_128, "abc", Ref);
      C.Update ("abc");
      C.Finish;
      while Pos <= Result'Last loop
         declare
            N : constant Natural := Natural'Min (Chunks (K mod Chunks'Length),
                                                 Natural (Result'Last - Pos + 1));
         begin
            Squeeze (C, Result (Pos .. Pos + Stream_Element_Offset (N) - 1));
            Pos := Pos + Stream_Element_Offset (N);
            K   := K + 1;
         end;
      end loop;
      T.Assert (Result = Ref, "Streamed SHAKE-128 squeeze differs from one-shot");
      Util.Tests.Assert_Equals (T, V_SHAKE_128_ABC_64, Hex_Enc.Encode_Binary (Ref (1 .. 64)),
                                "SHAKE-128 first 64 bytes");
   end Test_Streaming_Squeeze;

end Util.Encoders.SHA3.Tests;
