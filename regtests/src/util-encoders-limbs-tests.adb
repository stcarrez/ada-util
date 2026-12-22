-----------------------------------------------------------------------
--  util-encoders-limbs-tests - Limbs (256-bit limb arithmetic) tests
--  Copyright (C) 2026 Stephane Carrez
--  Written by Stephane Carrez (Stephane.Carrez@gmail.com)
--  SPDX-License-Identifier: Apache-2.0
-----------------------------------------------------------------------
with Util.Test_Caller;

package body Util.Encoders.Limbs.Tests is

   package Caller is new Util.Test_Caller (Test, "Encoders.Limbs");

   use type Limb;
   function To_Hex (W : in Wide17) return String;
   function To_Hex (A : in Limbs8) return String;

   Hex_Dec : constant Util.Encoders.Decoder := Util.Encoders.Create ("hex");
   Hex_Enc : constant Util.Encoders.Encoder := Util.Encoders.Create ("hex");

   function From_Hex (S : in String) return Limbs8 is (From_Bytes (Hex_Dec.Decode_Binary (S)));

   function To_Hex (A : in Limbs8) return String is
      B : Ada.Streams.Stream_Element_Array (1 .. 32);
   begin
      To_Bytes (A, B);
      return Hex_Enc.Encode_Binary (B);
   end To_Hex;

   function To_Hex (W : in Wide17) return String is
      B : Ada.Streams.Stream_Element_Array (1 .. 64);
   begin
      --  Limbs 0..15 hold the 512-bit product; limb 16 is always zero for a product.
      for I in 0 .. 15 loop
         declare
            Off : constant Ada.Streams.Stream_Element_Offset
              := B'First + Ada.Streams.Stream_Element_Offset (4 * (15 - I));
         begin
            B (Off .. Off + 3) := Hex_Dec.Decode_Binary (Hex_Enc.Encode_Unsigned_32 (W (I)));
         end;
      end loop;
      return Hex_Enc.Encode_Binary (B);
   end To_Hex;

   --  P-256 prime and order.
   P : constant Limbs8 := From_Hex
     ("FFFFFFFF00000001000000000000000000000000FFFFFFFFFFFFFFFFFFFFFFFF");
   N : constant Limbs8 := From_Hex
     ("FFFFFFFF00000000FFFFFFFFFFFFFFFFBCE6FAADA7179E84F3B9CAC2FC632551");
   A : constant Limbs8 := From_Hex
     ("0123456789ABCDEF0123456789ABCDEF0123456789ABCDEF0123456789ABCDEF");
   B : constant Limbs8 := From_Hex
     ("FEDCBA9876543210FEDCBA9876543210FEDCBA9876543210FEDCBA9876543210");

   procedure Add_Tests (Suite : in Util.Tests.Access_Test_Suite) is
   begin
      Caller.Add_Test (Suite, "Test Util.Encoders.Limbs.Add_Sub", Test_Add_Sub'Access);
      Caller.Add_Test (Suite, "Test Util.Encoders.Limbs.Mul_Wide", Test_Mul_Wide'Access);
      Caller.Add_Test (Suite, "Test Util.Encoders.Limbs.Mod", Test_Mod'Access);
      Caller.Add_Test (Suite, "Test Util.Encoders.Limbs.Montgomery", Test_Montgomery'Access);
      Caller.Add_Test (Suite, "Test Util.Encoders.Limbs.Bytes", Test_Bytes'Access);
   end Add_Tests;

   Zero_Hex : constant String (1 .. 64) := [others => '0'];
   FF_Hex   : constant String (1 .. 64) := [others => 'F'];

   procedure Test_Add_Sub (T : in out Test) is
      Carry  : Limb;
      Borrow : Limb;
      R      : Limbs8;
      Max    : constant Limbs8 := [others => 16#FFFFFFFF#];
   begin
      --  (2^256 - 1) + 1 = 0 with carry 1.
      R := Add (Max, One, Carry);
      T.Assert (To_Hex (R) = Zero_Hex, "Add overflow sum");
      T.Assert (Carry = 1, "Add overflow carry");
      --  0 - 1 = 2^256 - 1 with borrow 1.
      R := Sub (Zero, One, Borrow);
      T.Assert (To_Hex (R) = FF_Hex, "Sub borrow result");
      T.Assert (Borrow = 1, "Sub borrow flag");
      --  A + B = 2^256 - 1 without carry.
      R := Add (A, B, Carry);
      T.Assert (Carry = 0, "Unexpected carry");
      T.Assert (To_Hex (R) = FF_Hex, "Bad sum");
      T.Assert (Ge (R, A) and then not Ge (A, R), "Bad Ge");
      T.Assert (Get_Bit (One, 0) and then not Get_Bit (One, 1) and then Get_Bit (Max, 255),
                "Bad Get_Bit");
      T.Assert (Is_Zero (Zero) and then not Is_Zero (One), "Bad Is_Zero");
   end Test_Add_Sub;

   procedure Test_Mul_Wide (T : in out Test) is
   begin
      T.Assert (To_Hex (Mul_Wide (A, B)) =
                ("0121FA00AD77D742247ACC9140513B7447D39F21D32A9FA66B2C71B2660403D8"
                 & "8C4150419DEDB98668E87DB10B145554458FAB20783AF1222236D88FE5618CF0"),
                "Bad 256x256 product");
      T.Assert (To_Hex (Mul_Wide (A, Zero)) = Zero_Hex & Zero_Hex, "Bad zero product");
   end Test_Mul_Wide;

   procedure Test_Mod (T : in out Test) is
   begin
      T.Assert (To_Hex (Add_Mod (A, B, P)) =
                "00000000FFFFFFFEFFFFFFFFFFFFFFFFFFFFFFFF000000000000000000000000",
                "Bad Add_Mod");
      T.Assert (To_Hex (Sub_Mod (A, B, P)) =
                "02468ACE13579BDF02468ACF13579BDE02468AD013579BDE02468ACF13579BDE",
                "Bad Sub_Mod");
   end Test_Mod;

   procedure Test_Montgomery (T : in out Test) is
      PCtx : constant Mont_Ctx := Create_Mont_Ctx (P);
      NCtx : constant Mont_Ctx := Create_Mont_Ctx (N);
   begin
      --  Known P-256 / order Montgomery parameters.
      T.Assert (PCtx.MPrime = 16#00000001#, "Bad P MPrime");
      T.Assert (To_Hex (PCtx.R2) =
                "00000004FFFFFFFDFFFFFFFFFFFFFFFEFFFFFFFBFFFFFFFF0000000000000003",
                "Bad P R2");
      T.Assert (To_Hex (PCtx.R_Mont) =
                "00000000FFFFFFFEFFFFFFFFFFFFFFFFFFFFFFFF000000000000000000000001",
                "Bad P R_Mont");
      T.Assert (NCtx.MPrime = 16#EE00BC4F#, "Bad N MPrime");
      T.Assert (To_Hex (NCtx.R2) =
                "66E12D94F3D956202845B2392B6BEC594699799C49BD6FA683244C95BE79EEA2",
                "Bad N R2");
      T.Assert (To_Hex (NCtx.R_Mont) =
                "00000000FFFFFFFF00000000000000004319055258E8617B0C46353D039CDAAF",
                "Bad N R_Mont");

      --  Mont_Mul(To_Mont(a), To_Mont(b)) = To_Mont(a*b mod M).
      T.Assert (To_Hex (From_Mont (Mont_Mul (To_Mont (A, PCtx), To_Mont (B, PCtx), PCtx), PCtx)) =
                "75E0FB4DFBE38A54F2F1809043CD2B48A801BD52C02492164D2810A05C7A8411",
                "Bad a*b mod p");
      T.Assert (To_Hex (From_Mont (Mont_Mul (To_Mont (A, NCtx), To_Mont (B, NCtx), NCtx), NCtx)) =
                "8533A1D491863C17E969ADB91A2E056E9CBEE1672E03CCE3BF9BBD9F3D39F048",
                "Bad a*b mod n");
      T.Assert (To_Hex (From_Mont (Mont_Mul (To_Mont (A, PCtx), To_Mont (A, PCtx), PCtx), PCtx)) =
                "007336C2900ECE6997DD92C64701E80DE1AA109CB50C5A9326E596A18F0A9AA9",
                "Bad a*a mod p");

      --  Mont_Exp with p-2 is the field inverse.
      declare
         PM2 : constant Limbs8 := From_Hex
           ("FFFFFFFF00000001000000000000000000000000FFFFFFFFFFFFFFFFFFFFFFFD");
      begin
         T.Assert (To_Hex (From_Mont (Mont_Exp (To_Mont (A, PCtx), PM2, PCtx), PCtx)) =
                   "DE81EB370AF1F92CC7B6D08F0A124A1EC6DE1A033B9B93DE117B5254F0490691",
                   "Bad a^-1 mod p");
      end;
   end Test_Montgomery;

   procedure Test_Bytes (T : in out Test) is
      Buf : Ada.Streams.Stream_Element_Array (1 .. 32);
   begin
      T.Assert (To_Hex (From_Hex ("0123456789ABCDEF0123456789ABCDEF0123456789ABCD"
                & "EF0123456789ABCDEF")) = "0123456789ABCDEF0123456789ABCDEF01234"
                & "56789ABCDEF0123456789ABCDEF", "Bad From_Bytes");
      To_Bytes (A, Buf);
      T.Assert (Hex_Enc.Encode_Binary (Buf) =
                "0123456789ABCDEF0123456789ABCDEF0123456789ABCDEF0123456789ABCDEF",
                "Bad To_Bytes");
   end Test_Bytes;

end Util.Encoders.Limbs.Tests;
