-----------------------------------------------------------------------
--  util-encoders-ml-ring -- Generic ring R_q = Z_q[X]/(X^256 + 1) with NTT
--  Copyright (C) 2026 Stephane Carrez
--  Written by Stephane Carrez (Stephane.Carrez@gmail.com)
--  SPDX-License-Identifier: Apache-2.0
-----------------------------------------------------------------------

package body Util.Encoders.ML.Ring is

   use type Interfaces.Unsigned_64;

   --  Aliases for the generic formal parameters used only in this body.
   QINV  : constant Interfaces.Unsigned_32 := QINV_In;
   Zetas : constant Zeta_Table := Zetas_In;

   --  ------------------------------
   --  Compute A + B mod q (A, B < Q).
   --  ------------------------------
   function Add_Mod (A, B : in Interfaces.Unsigned_32) return Interfaces.Unsigned_32 is
      R : constant Interfaces.Unsigned_32 := A + B;
   begin
      if R >= Q then
         return R - Q;
      else
         return R;
      end if;
   end Add_Mod;

   --  ------------------------------
   --  Compute A - B mod q (A, B < Q).
   --  ------------------------------
   function Sub_Mod (A, B : in Interfaces.Unsigned_32) return Interfaces.Unsigned_32 is
   begin
      if A >= B then
         return A - B;
      else
         return Q - (B - A);
      end if;
   end Sub_Mod;

   --  ------------------------------
   --  Compute A * B mod q.
   --  ------------------------------
   function Mul_Mod (A, B : in Interfaces.Unsigned_32) return Interfaces.Unsigned_32 is
     (Interfaces.Unsigned_32 ((Interfaces.Unsigned_64 (A) * Interfaces.Unsigned_64 (B))
                               mod Interfaces.Unsigned_64 (Q)));

   --  N_INV * 2^32 mod q (Montgomery form of the inverse of N).
   R2 : constant Interfaces.Unsigned_64 := 2 ** 32;

   N_INV_MONT : constant Interfaces.Unsigned_32
     := Mul_Mod (N_INV, Interfaces.Unsigned_32 (R2 mod Interfaces.Unsigned_64 (Q)));

   --  ------------------------------
   --  Montgomery reduction: compute A * 2^-32 mod q, with 0 <= A < Q * 2^32.
   --  ------------------------------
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

   --  ------------------------------
   --  R := A + B (coefficient-wise, modulo q).
   --  ------------------------------
   procedure Add (A, B : in Poly; R : out Poly) is
   begin
      for J in 0 .. N - 1 loop
         R (J) := Add_Mod (A (J), B (J));
      end loop;
   end Add;

   --  ------------------------------
   --  R := A - B (coefficient-wise, modulo q).
   --  ------------------------------
   procedure Sub (A, B : in Poly; R : out Poly) is
   begin
      for J in 0 .. N - 1 loop
         R (J) := Sub_Mod (A (J), B (J));
      end loop;
   end Sub;

   --  ------------------------------
   --  Map the polynomial to its NTT representation (FIPS 204, Algorithm 9).
   --  ------------------------------
   procedure NTT (A : in out Poly) is
      K   : Natural := 0;
      Len : Natural := N / 2;
   begin
      while Len > 0 loop
         declare
            Start : Natural := 0;
         begin
            while Start < N loop
               K := K + 1;
               declare
                  Z : constant Interfaces.Unsigned_32 := Zetas (K);
               begin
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

   --  ------------------------------
   --  Inverse NTT (FIPS 204, Algorithm 10): map a polynomial in NTT
   --  representation back to the normal representation.
   --  ------------------------------
   procedure Inv_NTT (A : in out Poly) is
      K   : Natural := N;
      Len : Natural := 1;
   begin
      while Len < N loop
         declare
            Start : Natural := 0;
         begin
            while Start < N loop
               K := K - 1;
               declare
                  Z : constant Interfaces.Unsigned_32
                    := (if Zetas (K) = 0 then 0 else Q - Zetas (K));
               begin
                  for J in Start .. Start + Len - 1 loop
                     declare
                        T : constant Interfaces.Unsigned_32 := A (J);
                     begin
                        A (J)       := Add_Mod (T, A (J + Len));
                        A (J + Len) := Mont_Reduce
                          (Interfaces.Unsigned_64 (Z)
                           * Interfaces.Unsigned_64 (Sub_Mod (T, A (J + Len))));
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

   --  ------------------------------
   --  Pointwise multiplication of two polynomials in NTT representation.
   --  ------------------------------
   procedure Pointwise_Mul (A, B : in Poly; R : out Poly) is
   begin
      for J in 0 .. N - 1 loop
         R (J) := Mul_Mod (A (J), B (J));
      end loop;
   end Pointwise_Mul;

   --  ------------------------------
   --  R := A * B in the ring R_q (negacyclic convolution), computed with
   --  the NTT.
   --  ------------------------------
   procedure Mul (A, B : in Poly; R : out Poly) is
      X : Poly := A;
      Y : Poly := B;
   begin
      NTT (X);
      NTT (Y);
      Pointwise_Mul (X, Y, R);
      Inv_NTT (R);
   end Mul;

end Util.Encoders.ML.Ring;
