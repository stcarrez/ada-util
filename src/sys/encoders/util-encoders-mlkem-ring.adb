-----------------------------------------------------------------------
--  util-encoders-mlkem-ring -- Polynomial ring arithmetic for ML-KEM (FIPS 203)
--  Copyright (C) 2026 Stephane Carrez
--  Written by Stephane Carrez (Stephane.Carrez@gmail.com)
--  SPDX-License-Identifier: Apache-2.0
-----------------------------------------------------------------------

with Util.Encoders.ML;

package body Util.Encoders.MLKEM.Ring is

   use type Interfaces.Unsigned_64;

   --  -q^(-1) mod 2^32, used by the Montgomery reduction.
   QINV : constant Interfaces.Unsigned_32 := 16#94570CFF#;

   --  The inverse of 128 modulo q (the incomplete NTT has 7 stages, so the
   --  inverse NTT scales by 128^-1 mod q).
   N_INV : constant Interfaces.Unsigned_32 := 3303;

   --  The primitive 256-th root of unity: 17^128 = -1 mod 3329.
   Zeta : constant Interfaces.Unsigned_32 := 17;

   function Make_Zetas return Util.Encoders.ML.Zeta_Table;
   function Pow_Mod (B, E : in Interfaces.Unsigned_32) return Interfaces.Unsigned_32;
   function Bitrev7 (V : in Interfaces.Unsigned_32) return Interfaces.Unsigned_32;

   function Add_Mod (A, B : in Interfaces.Unsigned_32) return Interfaces.Unsigned_32 is
      R : constant Interfaces.Unsigned_32 := A + B;
   begin
      if R >= Q then
         return R - Q;
      else
         return R;
      end if;
   end Add_Mod;

   function Sub_Mod (A, B : in Interfaces.Unsigned_32) return Interfaces.Unsigned_32 is
   begin
      if A >= B then
         return A - B;
      else
         return Q - (B - A);
      end if;
   end Sub_Mod;

   function Mul_Mod (A, B : in Interfaces.Unsigned_32) return Interfaces.Unsigned_32 is
     (Interfaces.Unsigned_32 ((Interfaces.Unsigned_64 (A) * Interfaces.Unsigned_64 (B))
                               mod Interfaces.Unsigned_64 (Q)));

   function Mont_Reduce (A : in Interfaces.Unsigned_64) return Interfaces.Unsigned_32 is
      use Interfaces;
      M : constant Unsigned_64 := (A and 16#FFFF_FFFF#) * Unsigned_64 (QINV);
      T : constant Unsigned_64 := Shift_Right (A + (M and 16#FFFF_FFFF#) * Unsigned_64 (Q), 32);
      R : Unsigned_64 := T;
   begin
      if R >= Unsigned_64 (Q) then
         R := R - Unsigned_64 (Q);
      end if;
      return Unsigned_32 (R);
   end Mont_Reduce;

   --  Reverse the 7 low bits of V.
   function Bitrev7 (V : in Interfaces.Unsigned_32) return Interfaces.Unsigned_32 is
      use Interfaces;
      R : Unsigned_32 := 0;
   begin
      for I in 0 .. 6 loop
         R := Shift_Left (R, 1) or ((V / (2 ** I)) mod 2);
      end loop;
      return R;
   end Bitrev7;

   --  B^E mod q (square-and-multiply).
   function Pow_Mod (B, E : in Interfaces.Unsigned_32) return Interfaces.Unsigned_32 is
      use Interfaces;
      R : Unsigned_32 := 1;
      Base : Unsigned_32 := B;
      X : Unsigned_32 := E;
   begin
      while X > 0 loop
         if (X and 1) = 1 then
            R := Mul_Mod (R, Base);
         end if;
         Base := Mul_Mod (Base, Base);
         X := Shift_Right (X, 1);
      end loop;
      return R;
   end Pow_Mod;

   --  Twiddle factors in Montgomery form (FIPS 203): zetas[k] = zeta^bitrev7(k),
   --  multiplied by 2^32 mod q.  Index 0 is unused by the NTT loops.
   function Make_Zetas return Util.Encoders.ML.Zeta_Table is
      R2  : constant Interfaces.Unsigned_32 := Pow_Mod (2, 32);  --  2^32 mod q
      T   : Util.Encoders.ML.Zeta_Table (0 .. 127);
   begin
      for K in 0 .. 127 loop
         T (K) := Mul_Mod (Pow_Mod (Zeta, Bitrev7 (Interfaces.Unsigned_32 (K))), R2);
      end loop;
      return T;
   end Make_Zetas;

   Zetas : constant Util.Encoders.ML.Zeta_Table (0 .. 127) := Make_Zetas;

   --  N_INV * 2^32 mod q (Montgomery form of the inverse of N).
   N_INV_MONT : constant Interfaces.Unsigned_32 := Mul_Mod (N_INV, Pow_Mod (2, 32));

   procedure Add (A, B : in Poly; R : out Poly) is
   begin
      for J in 0 .. N - 1 loop
         R (J) := Add_Mod (A (J), B (J));
      end loop;
   end Add;

   procedure Sub (A, B : in Poly; R : out Poly) is
   begin
      for J in 0 .. N - 1 loop
         R (J) := Sub_Mod (A (J), B (J));
      end loop;
   end Sub;

   --  Map the polynomial to its NTT representation (FIPS 203, Algorithm 9:
   --  the incomplete NTT with 7 stages).
   procedure NTT (A : in out Poly) is
      K   : Natural := 1;
      Len : Natural := N / 2;
   begin
      while Len >= 2 loop
         declare
            Start : Natural := 0;
         begin
            while Start < N loop
               declare
                  Z : constant Interfaces.Unsigned_32 := Zetas (K);
               begin
                  K := K + 1;
                  for J in Start .. Start + Len - 1 loop
                     declare
                        T : constant Interfaces.Unsigned_32
                          := Mont_Reduce (Interfaces.Unsigned_64 (Z)
                                          * Interfaces.Unsigned_64 (A (J + Len)));
                     begin
                        A (J + Len) := Sub_Mod (A (J), T);
                        A (J)       := Add_Mod (A (J), T);
                     end;
                  end loop;
               end;
               Start := Start + 2 * Len;
            end loop;
         end;
         Len := Len / 2;
      end loop;
   end NTT;

   --  Map a polynomial in NTT representation back to the normal representation
   --  (FIPS 203, Algorithm 10).
   procedure Inv_NTT (A : in out Poly) is
      K   : Natural := 127;
      Len : Natural := 2;
   begin
      while Len < N loop
         declare
            Start : Natural := 0;
         begin
            while Start < N loop
               declare
                  Z : constant Interfaces.Unsigned_32 := Zetas (K);
               begin
                  K := K - 1;
                  for J in Start .. Start + Len - 1 loop
                     declare
                        T : constant Interfaces.Unsigned_32 := A (J);
                     begin
                        A (J)       := Add_Mod (T, A (J + Len));
                        A (J + Len) := Mont_Reduce
                          (Interfaces.Unsigned_64 (Z)
                           * Interfaces.Unsigned_64 (Sub_Mod (A (J + Len), T)));
                     end;
                  end loop;
               end;
               Start := Start + 2 * Len;
            end loop;
         end;
         Len := Len * 2;
      end loop;
      --  Scale by N^-1 mod q (in Montgomery form).
      for J in 0 .. N - 1 loop
         A (J) := Mont_Reduce (Interfaces.Unsigned_64 (N_INV_MONT)
                               * Interfaces.Unsigned_64 (A (J)));
      end loop;
   end Inv_NTT;

   --  Pointwise multiplication of two polynomials in NTT representation
   --  (FIPS 203, MultiplyNTTs): the 128 pairs are multiplied in the CRT
   --  domain of X^256 + 1 = prod (X^2 - zeta^(2i+1)).
   procedure Multiply_NTTs (A, B : in Poly; R : out Poly) is
   begin
      for I in 0 .. N / 4 - 1 loop
         declare
            Z  : constant Interfaces.Unsigned_32 := Zetas (64 + I);
         begin
            R (4 * I)     := Add_Mod
              (Mul_Mod (A (4 * I), B (4 * I)),
               Mont_Reduce (Interfaces.Unsigned_64 (Z)
                            * Interfaces.Unsigned_64 (Mul_Mod (A (4 * I + 1), B (4 * I + 1)))));
            R (4 * I + 1) := Add_Mod (Mul_Mod (A (4 * I), B (4 * I + 1)),
                                      Mul_Mod (A (4 * I + 1), B (4 * I)));
            R (4 * I + 2) := Sub_Mod
              (Mul_Mod (A (4 * I + 2), B (4 * I + 2)),
               Mont_Reduce (Interfaces.Unsigned_64 (Z)
                            * Interfaces.Unsigned_64 (Mul_Mod (A (4 * I + 3), B (4 * I + 3)))));
            R (4 * I + 3) := Add_Mod (Mul_Mod (A (4 * I + 2), B (4 * I + 3)),
                                      Mul_Mod (A (4 * I + 3), B (4 * I + 2)));
         end;
      end loop;
   end Multiply_NTTs;

   procedure Mul (A, B : in Poly; R : out Poly) is
      X : Poly := A;
      Y : Poly := B;
   begin
      NTT (X);
      NTT (Y);
      Multiply_NTTs (X, Y, R);
      Inv_NTT (R);
   end Mul;

end Util.Encoders.MLKEM.Ring;
