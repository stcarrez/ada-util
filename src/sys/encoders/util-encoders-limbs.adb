-----------------------------------------------------------------------
--  util-encoders-limbs -- 256-bit limb arithmetic (shared Montgomery toolbox)
--  Copyright (C) 2026 Stephane Carrez
--  Written by Stephane Carrez (Stephane.Carrez@gmail.com)
--  SPDX-License-Identifier: Apache-2.0
-----------------------------------------------------------------------

package body Util.Encoders.Limbs is

   use type Interfaces.Unsigned_64;
   use type Limb;

   function MPrime_Of (M : in Limbs8) return Limb;

   function Is_Zero (A : in Limbs8) return Boolean is
   begin
      for I in A'Range loop
         if A (I) /= 0 then
            return False;
         end if;
      end loop;
      return True;
   end Is_Zero;

   function Ge (A, B : in Limbs8) return Boolean is
   begin
      for I in reverse 0 .. 7 loop
         if A (I) < B (I) then
            return False;
         elsif A (I) > B (I) then
            return True;
         end if;
      end loop;
      return True;
   end Ge;

   function Add (A, B : in Limbs8; Carry : out Limb) return Limbs8 is
      R : Limbs8;
      C : Interfaces.Unsigned_64 := 0;
   begin
      for I in 0 .. 7 loop
         declare
            S : constant Interfaces.Unsigned_64
              := Interfaces.Unsigned_64 (A (I)) + Interfaces.Unsigned_64 (B (I)) + C;
         begin
            R (I) := Limb (S and 16#FFFF_FFFF#);
            C := Interfaces.Shift_Right (S, 32);
         end;
      end loop;
      Carry := Limb (C);
      return R;
   end Add;

   function Sub (A, B : in Limbs8; Borrow : out Limb) return Limbs8 is
      R  : Limbs8;
      Br : Interfaces.Unsigned_64 := 0;
   begin
      for I in 0 .. 7 loop
         declare
            Ai : constant Interfaces.Unsigned_64 := Interfaces.Unsigned_64 (A (I));
            Bi : constant Interfaces.Unsigned_64 := Interfaces.Unsigned_64 (B (I)) + Br;
         begin
            if Ai >= Bi then
               R (I) := Limb (Ai - Bi);
               Br := 0;
            else
               R (I) := Limb (Ai + 16#1_0000_0000# - Bi);
               Br := 1;
            end if;
         end;
      end loop;
      Borrow := Limb (Br);
      return R;
   end Sub;

   --  Wide := A * B (schoolbook multiplication of 8-limb numbers).
   function Mul_Wide (A, B : in Limbs8) return Wide17 is
      C : Wide17 := [others => 0];
   begin
      for I in 0 .. 7 loop
         declare
            Carry : Interfaces.Unsigned_64 := 0;
            K     : Natural := I + 8;
         begin
            for J in 0 .. 7 loop
               declare
                  V : constant Interfaces.Unsigned_64
                    := Interfaces.Unsigned_64 (A (I)) * Interfaces.Unsigned_64 (B (J))
                         + Interfaces.Unsigned_64 (C (I + J)) + Carry;
               begin
                  C (I + J) := Limb (V and 16#FFFF_FFFF#);
                  Carry := Interfaces.Shift_Right (V, 32);
               end;
            end loop;
            while Carry /= 0 loop
               declare
                  V : constant Interfaces.Unsigned_64
                    := Interfaces.Unsigned_64 (C (K)) + Carry;
               begin
                  C (K) := Limb (V and 16#FFFF_FFFF#);
                  Carry := Interfaces.Shift_Right (V, 32);
                  K := K + 1;
               end;
            end loop;
         end;
      end loop;
      return C;
   end Mul_Wide;

   function Get_Bit (A : in Limbs8; I : in Natural) return Boolean is
   begin
      return (A (I / 32) and Interfaces.Shift_Left (1, I mod 32)) /= 0;
   end Get_Bit;

   function Add_Mod (A, B, M : in Limbs8) return Limbs8 is
      Carry : Limb;
      R     : constant Limbs8 := Add (A, B, Carry);
   begin
      if Carry /= 0 or else Ge (R, M) then
         declare
            Ignore : Limb;
            T      : constant Limbs8 := Sub (R, M, Ignore);
         begin
            return T;
         end;
      end if;
      return R;
   end Add_Mod;

   function Sub_Mod (A, B, M : in Limbs8) return Limbs8 is
      Borrow : Limb;
      R      : constant Limbs8 := Sub (A, B, Borrow);
   begin
      if Borrow /= 0 then
         declare
            Ignore : Limb;
            T      : constant Limbs8 := Add (R, M, Ignore);
         begin
            return T;
         end;
      end if;
      return R;
   end Sub_Mod;

   --  ====================== Montgomery multiplication ======================

   function Redc (T : in Wide17; M : in Limbs8; MPrime : in Limb) return Limbs8 is
      W : Wide17 := [others => 0];
      C : Interfaces.Unsigned_64;
      R : Limbs8;
   begin
      W (0 .. 16) := T (0 .. 16);
      for I in 0 .. 7 loop
         declare
            Mp : constant Limb := W (I) * MPrime;  --  mod 2^32 by wrap around
            J  : Natural;
         begin
            C := 0;
            for J in 0 .. 7 loop
               declare
                  S : constant Interfaces.Unsigned_64
                    := Interfaces.Unsigned_64 (W (I + J))
                    + Interfaces.Unsigned_64 (Mp) * Interfaces.Unsigned_64 (M (J)) + C;
               begin
                  W (I + J) := Limb (S and 16#FFFF_FFFF#);
                  C := Interfaces.Shift_Right (S, 32);
               end;
            end loop;
            J := I + 8;
            while C /= 0 loop
               declare
                  S : constant Interfaces.Unsigned_64
                    := Interfaces.Unsigned_64 (W (J)) + C;
               begin
                  W (J) := Limb (S and 16#FFFF_FFFF#);
                  C := Interfaces.Shift_Right (S, 32);
                  J := J + 1;
               end;
            end loop;
         end;
      end loop;
      --  The low 8 limbs are now zero: the result is W shifted right by 8 limbs
      --  (it is < 2M and can have a 9th limb).
      for I in 0 .. 7 loop
         R (I) := W (I + 8);
      end loop;
      --  The result is < 2M: reduce it once (a set 9th limb means >= 2^256 > M).
      if W (16) /= 0 or else Ge (R, M) then
         declare
            Ignore : Limb;
            T2     : constant Limbs8 := Sub (R, M, Ignore);
         begin
            return T2;
         end;
      end if;
      return R;
   end Redc;

   --  Return -M^-1 mod 2^32 (Newton iteration on the low limb, M must be odd).
   function MPrime_Of (M : in Limbs8) return Limb is
      X : Limb := M (0);  --  M(0)^2 = 1 mod 8 for an odd M(0)
   begin
      for I in 1 .. 4 loop  --  3 -> 6 -> 12 -> 24 -> 48 bits of precision
         X := X * (2 - M (0) * X);  --  all arithmetic mod 2^32 by wrap around
      end loop;
      return -X;
   end MPrime_Of;

   function Create_Mont_Ctx (M : in Limbs8) return Mont_Ctx is
      MPrime : constant Limb := MPrime_Of (M);
      T512   : Wide17 := [others => 0];
      R_Mont : Limbs8;
      --  R2 = R^2 mod M = R_Mont * 2^256 mod M (256 doublings mod M).
      R2     : Limbs8;
   begin
      T512 (16) := 1;  --  T = 2^512, Redc(T) = R mod M
      R_Mont := Redc (T512, M, MPrime);
      R2 := R_Mont;
      for I in 1 .. 256 loop
         R2 := Add_Mod (R2, R2, M);
      end loop;
      return (M      => M,
              MPrime => MPrime,
              R2     => R2,
              R_Mont => R_Mont);
   end Create_Mont_Ctx;

   function To_Mont (A : in Limbs8; Ctx : in Mont_Ctx) return Limbs8 is
   begin
      return Redc (Mul_Wide (A, Ctx.R2), Ctx.M, Ctx.MPrime);
   end To_Mont;

   function From_Mont (A : in Limbs8; Ctx : in Mont_Ctx) return Limbs8 is
      T : Wide17 := [others => 0];
   begin
      for I in 0 .. 7 loop
         T (I) := A (I);
      end loop;
      return Redc (T, Ctx.M, Ctx.MPrime);
   end From_Mont;

   function Mont_Mul (A, B : in Limbs8; Ctx : in Mont_Ctx) return Limbs8 is
   begin
      return Redc (Mul_Wide (A, B), Ctx.M, Ctx.MPrime);
   end Mont_Mul;

   function Mont_Exp (A, E : in Limbs8; Ctx : in Mont_Ctx) return Limbs8 is
      Result : Limbs8 := Ctx.R_Mont;
      Base   : constant Limbs8 := A;
   begin
      for I in reverse 0 .. 255 loop
         Result := Mont_Mul (Result, Result, Ctx);
         if Get_Bit (E, I) then
            Result := Mont_Mul (Result, Base, Ctx);
         end if;
      end loop;
      return Result;
   end Mont_Exp;

   --  ====================== Byte conversion (big-endian) ======================

   function From_Bytes (Data : in Ada.Streams.Stream_Element_Array) return Limbs8 is
      R : Limbs8 := [others => 0];
   begin
      for I in Data'Range loop
         declare
            Byte_Index : constant Natural := Natural (Data'Last - I);  --  0 = least significant
            Limb_Index : constant Natural := Byte_Index / 4;
            Shift      : constant Natural := (Byte_Index mod 4) * 8;
         begin
            if Limb_Index < 8 then
               R (Limb_Index) := R (Limb_Index)
                 or Interfaces.Shift_Left (Limb (Data (I)), Shift);
            end if;
         end;
      end loop;
      return R;
   end From_Bytes;

   procedure To_Bytes (A : in Limbs8; Data : out Ada.Streams.Stream_Element_Array) is
   begin
      Data := [others => 0];
      for I in reverse Data'Range loop
         declare
            Byte_Index : constant Natural := Natural (Data'Last - I);  --  0 = least significant
            Limb_Index : constant Natural := Byte_Index / 4;
            Shift      : constant Natural := (Byte_Index mod 4) * 8;
            V          : constant Limb := Interfaces.Shift_Right (A (Limb_Index), Shift);
         begin
            Data (I) := Ada.Streams.Stream_Element (V and 16#FF#);
         end;
      end loop;
   end To_Bytes;

end Util.Encoders.Limbs;
