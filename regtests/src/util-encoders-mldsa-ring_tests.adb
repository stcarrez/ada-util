-----------------------------------------------------------------------
--  util-encoders-mldsa-ring-tests - ML-DSA ring arithmetic tests
--  Copyright (C) 2026 Stephane Carrez
--  Written by Stephane Carrez (Stephane.Carrez@gmail.com)
--  SPDX-License-Identifier: Apache-2.0
-----------------------------------------------------------------------

with Util.Encoders.MLDSA.Ring;
with Util.Encoders.SHA3;
with Util.Test_Caller;

   use Util.Encoders.MLDSA.Ring;

package body Util.Encoders.MLDSA.Ring_Tests is

   use type Interfaces.Unsigned_32;
   use type Interfaces.Unsigned_64;

   package Caller is new Util.Test_Caller (Test, "Encoders.MLDSA.Ring");

   Hex_Enc : constant Util.Encoders.Encoder := Util.Encoders.Create ("hex");

   --  SHA3-256 digests (hexadecimal) of reference computations, used as
   --  known-answer vectors for the NTT and the ring multiplication.
   --  Digest of NTT(gen (1)) packed as 4-byte little-endian coefficients.
   KAT_NTT_Gen1  : constant String := "0F48EC36EA5D5C7BDCDD5844092F677A1DAAB10C"
                                          & "861541D6A0A31744AD8730E4";
   --  Digest of NTT(gen (7)).
   KAT_NTT_Gen7  : constant String := "F36E57A7B5A760487148790C83FA52BE290FEAE"
                                          & "76EC4CDBDD6F512F72A82456A";
   --  Digest of gen (1) * gen (2) in R_q.
   KAT_Mul_Gen12 : constant String := "44756B0123975F02206E98EEA65840AA3BA1B71"
                                          & "197DFA2A0A15F736C587D6F31";

   --  Build a deterministic polynomial: P (I) = (Seed * 2654435761 + I * 40503 + I^2 * 97) mod Q.
   function Gen_Poly (Seed : Natural) return Poly;

   --  Pack a polynomial as 4-byte little-endian coefficients.
   function Pack (P : in Poly) return Stream_Element_Array;

   --  Compute the SHA3-256 hexadecimal digest of the packed polynomial.
   function Poly_Digest (P : in Poly) return String;

   --  Schoolbook negacyclic convolution in R_q (reference for Mul).
   procedure Mul_Schoolbook (A, B : in Poly; R : out Poly);

   procedure Check_Poly_Equals (T    : in out Test;
                                A, B : in Poly;
                                Info : in String);

   procedure Add_Tests (Suite : in Util.Tests.Access_Test_Suite) is
   begin
      Caller.Add_Test (Suite, "Test Util.Encoders.MLDSA.Ring constants",
                       Test_Constants'Access);
      Caller.Add_Test (Suite, "Test Util.Encoders.MLDSA.Ring coefficient arithmetic",
                       Test_Coeff_Arithmetic'Access);
      Caller.Add_Test (Suite, "Test Util.Encoders.MLDSA.Ring Montgomery reduction",
                       Test_Mont_Reduce'Access);
      Caller.Add_Test (Suite, "Test Util.Encoders.MLDSA.Ring NTT vectors",
                       Test_NTT_Vectors'Access);
      Caller.Add_Test (Suite, "Test Util.Encoders.MLDSA.Ring NTT roundtrip",
                       Test_NTT_Roundtrip'Access);
      Caller.Add_Test (Suite, "Test Util.Encoders.MLDSA.Ring multiplication",
                       Test_Mul'Access);
      Caller.Add_Test (Suite, "Test Util.Encoders.MLDSA.Ring pointwise multiplication",
                       Test_Pointwise_Mul'Access);
   end Add_Tests;

   --  ------------------------------
   --  Build a deterministic polynomial.
   --  ------------------------------
   function Gen_Poly (Seed : Natural) return Poly is
      P : Poly;
   begin
      for I in 0 .. N - 1 loop
         P (I) := Coeff (Interfaces.Unsigned_32
                         ((Interfaces.Unsigned_64 (Seed) * 2_654_435_761
                           + Interfaces.Unsigned_64 (I) * 40_503
                           + Interfaces.Unsigned_64 (I) * Interfaces.Unsigned_64 (I) * 97)
                          mod Interfaces.Unsigned_64 (Q)));
      end loop;
      return P;
   end Gen_Poly;

   --  ------------------------------
   --  Pack a polynomial as 4-byte little-endian coefficients.
   --  ------------------------------
   function Pack (P : in Poly) return Stream_Element_Array is
      Data : Stream_Element_Array (1 .. Stream_Element_Offset (4 * N));
   begin
      for J in 0 .. N - 1 loop
         Store_LE32 (P (J), Data, Stream_Element_Offset (4 * J + 1));
      end loop;
      return Data;
   end Pack;

   --  ------------------------------
   --  Compute the SHA3-256 hexadecimal digest of the packed polynomial.
   --  ------------------------------
   function Poly_Digest (P : in Poly) return String is
      D : Stream_Element_Array (1 .. 32);
   begin
      Util.Encoders.SHA3.Hash (Util.Encoders.SHA3.SHA3_256, Pack (P), D);
      return Hex_Enc.Encode_Binary (D);
   end Poly_Digest;

   --  ------------------------------
   --  Schoolbook negacyclic convolution in R_q.
   --  ------------------------------
   procedure Mul_Schoolbook (A, B : in Poly; R : out Poly) is
   begin
      R := [others => 0];
      for I in 0 .. N - 1 loop
         for J in 0 .. N - 1 loop
            declare
               K : constant Natural := I + J;
               P : constant Interfaces.Unsigned_32 := Mul_Mod (A (I), B (J));
            begin
               if K < N then
                  R (K) := Add_Mod (R (K), P);
               else
                  R (K - N) := Sub_Mod (R (K - N), P);
               end if;
            end;
         end loop;
      end loop;
   end Mul_Schoolbook;

   --  ------------------------------
   --  Check that two polynomials are equal.
   --  ------------------------------
   procedure Check_Poly_Equals (T    : in out Test;
                                A, B : in Poly;
                                Info : in String) is
   begin
      for J in 0 .. N - 1 loop
         if A (J) /= B (J) then
            T.Assert (False, Info & ": coefficient" & J'Image & " differs");
            return;
         end if;
      end loop;
   end Check_Poly_Equals;

   --  ------------------------------
   --  Test the ring constants.
   --  ------------------------------
   procedure Test_Constants (T : in out Test) is
      Z256 : Interfaces.Unsigned_32 := 1;
   begin
      --  zeta is a primitive 512-th root of unity: zeta^256 = -1 mod q, zeta^512 = 1.
      for I in 1 .. 256 loop
         Z256 := Mul_Mod (Z256, Zeta);
      end loop;
      T.Assert (Z256 = Q - 1, "zeta^256 is not -1 mod q");
      Z256 := Mul_Mod (Z256, Z256);
      T.Assert (Z256 = 1, "zeta^512 is not 1 mod q");
      --  N_INV is the inverse of N modulo q.
      T.Assert (Mul_Mod (N_INV, Interfaces.Unsigned_32 (N)) = 1, "N_INV * N is not 1 mod q");
   end Test_Constants;

   --  ------------------------------
   --  Test the coefficient arithmetic modulo q.
   --  ------------------------------
   procedure Test_Coeff_Arithmetic (T : in out Test) is
   begin
      T.Assert (Add_Mod (0, 0) = 0, "0 + 0 /= 0");
      T.Assert (Add_Mod (Q - 1, 1) = 0, "(q-1) + 1 /= 0");
      T.Assert (Add_Mod (123_456, 654_321) = 777_777, "123456 + 654321 /= 777777");
      T.Assert (Sub_Mod (0, 1) = Q - 1, "0 - 1 /= q-1");
      T.Assert (Sub_Mod (5, 3) = 2, "5 - 3 /= 2");
      T.Assert (Sub_Mod (3, 5) = Q - 2, "3 - 5 /= q-2");
      T.Assert (Mul_Mod (0, Q - 1) = 0, "0 * (q-1) /= 0");
      T.Assert (Mul_Mod (1, Q - 1) = Q - 1, "1 * (q-1) /= q-1");
      T.Assert (Mul_Mod (Q - 1, Q - 1) = 1, "(q-1)^2 /= 1 mod q");
      T.Assert (Mul_Mod (123_456, 654_321) = 1_013_913, "invalid product");
   end Test_Coeff_Arithmetic;

   --  ------------------------------
   --  Test the Montgomery reduction.
   --  ------------------------------
   procedure Test_Mont_Reduce (T : in out Test) is
      use Interfaces;
      --  2^32 mod q, the Montgomery factor.
      Mont    : constant Unsigned_32 := 4_193_792;
      Samples : constant array (0 .. 4) of Unsigned_32 := [0, 1, 2, 123_456, Q - 1];
      Values  : constant array (0 .. 3) of Unsigned_32 := [1, 42, 123_456, Q - 1];
   begin
      --  Mont_Reduce (x * 2^32) = x mod q.
      for X of Samples loop
         T.Assert (Mont_Reduce (Unsigned_64 (X) * Unsigned_64 (Mont)) = X,
                   "Mont_Reduce(x * 2^32) /= x");
      end loop;
      --  Mont_Reduce (a * b) = a * b * 2^-32 mod q.
      T.Assert (Mont_Reduce (Unsigned_64 (123_456) * Unsigned_64 (654_321)) = 8_163_209,
                "invalid Mont_Reduce (123456*654321)");
      T.Assert (Mont_Reduce (Unsigned_64 (Q - 1) * Unsigned_64 (Q - 1)) = 8_265_825,
                "invalid Mont_Reduce ((q-1)^2)");
      --  Mont_Reduce (Mont(a) * b) = a * b mod q.
      for X of Values loop
         for Y of Values loop
            T.Assert (Mont_Reduce (Unsigned_64 (Mul_Mod (X, Mont)) * Unsigned_64 (Y))
                      = Mul_Mod (X, Y),
                      "Mont_Reduce(Mont(a)*b) /= a*b mod q");
         end loop;
      end loop;
   end Test_Mont_Reduce;

   --  ------------------------------
   --  Test the NTT against known-answer digests.
   --  ------------------------------
   procedure Test_NTT_Vectors (T : in out Test) is
      P : Poly;
   begin
      --  NTT of the unit polynomial e0 is the all-ones vector.
      P := [others => 0];
      P (0) := 1;
      NTT (P);
      for J in 0 .. N - 1 loop
         T.Assert (P (J) = 1, "NTT(e0) is not the all-ones vector");
      end loop;

      P := Gen_Poly (1);
      NTT (P);
      Util.Tests.Assert_Equals (T, KAT_NTT_Gen1, Poly_Digest (P), "Invalid NTT(gen(1))");

      P := Gen_Poly (7);
      NTT (P);
      Util.Tests.Assert_Equals (T, KAT_NTT_Gen7, Poly_Digest (P), "Invalid NTT(gen(7))");
   end Test_NTT_Vectors;

   --  ------------------------------
   --  Test NTT followed by Inv_NTT is the identity.
   --  ------------------------------
   procedure Test_NTT_Roundtrip (T : in out Test) is
      P, R : Poly;
   begin
      for Seed in 1 .. 3 loop
         P := Gen_Poly (Seed);
         R := P;
         NTT (R);
         Inv_NTT (R);
         Check_Poly_Equals (T, R, P, "NTT/Inv_NTT roundtrip failed");
      end loop;
   end Test_NTT_Roundtrip;

   --  ------------------------------
   --  Test the ring multiplication.
   --  ------------------------------
   procedure Test_Mul (T : in out Test) is
      A, B, R, S : Poly;
      Zero       : constant Poly := [others => 0];
      E0         : Poly := [others => 0];
   begin
      E0 (0) := 1;

      A := Gen_Poly (1);
      B := Gen_Poly (2);
      Mul (A, B, R);

      --  Known-answer digest.
      Util.Tests.Assert_Equals (T, KAT_Mul_Gen12, Poly_Digest (R), "Invalid Mul(gen(1), gen(2))");

      --  The NTT-based multiplication matches the schoolbook negacyclic convolution.
      Mul_Schoolbook (A, B, S);
      Check_Poly_Equals (T, R, S, "Mul differs from schoolbook convolution");

      --  Neutral elements: a * 1 = a, a * 0 = 0.
      Mul (A, E0, R);
      Check_Poly_Equals (T, R, A, "a * 1 /= a");
      Mul (A, Zero, R);
      Check_Poly_Equals (T, R, Zero, "a * 0 /= 0");
   end Test_Mul;

   --  ------------------------------
   --  Test pointwise multiplication in NTT domain.
   --  ------------------------------
   procedure Test_Pointwise_Mul (T : in out Test) is
      A, B, AHat, BHat, C : Poly;
   begin
      A := Gen_Poly (1);
      B := Gen_Poly (2);
      AHat := A;
      BHat := B;
      NTT (AHat);
      NTT (BHat);
      Pointwise_Mul (AHat, BHat, C);
      Inv_NTT (C);

      Mul (A, B, AHat);
      Check_Poly_Equals (T, C, AHat, "Inv_NTT(Pointwise(NTT(a), NTT(b))) /= Mul(a, b)");
   end Test_Pointwise_Mul;

end Util.Encoders.MLDSA.Ring_Tests;
