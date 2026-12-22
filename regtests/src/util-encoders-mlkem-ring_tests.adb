-----------------------------------------------------------------------
--  util-encoders-mlkem-ring-tests - ML-KEM ring arithmetic tests
--  Copyright (C) 2026 Stephane Carrez
--  Written by Stephane Carrez (Stephane.Carrez@gmail.com)
--  SPDX-License-Identifier: Apache-2.0
-----------------------------------------------------------------------

with Interfaces;
with Util.Encoders.MLKEM.Ring;
with Util.Test_Caller;

package body Util.Encoders.MLKEM.Ring_Tests is

   use type Interfaces.Unsigned_32;
   use type Interfaces.Unsigned_64;

   use Util.Encoders.MLKEM.Ring;

   function Gen_Poly (Seed : in Natural) return Poly;
   procedure Mul_Schoolbook (A, B : in Poly; R : out Poly);
   procedure Check_Poly_Equals (T    : in out Test;
                                A, B : in Poly;
                                Info : in String);

   package Caller is new Util.Test_Caller (Test, "Encoders.MLKEM.Ring");

   --  Build a deterministic polynomial: P (I) = (Seed * 2654435761 + I * 40503 + I^2 * 97) mod Q.
   function Gen_Poly (Seed : in Natural) return Poly is
      P : Poly;
   begin
      for I in P'Range loop
         P (I) := Interfaces.Unsigned_32
           ((Interfaces.Unsigned_64 (Seed) * 2654435761
             + Interfaces.Unsigned_64 (I) * 40503
             + Interfaces.Unsigned_64 (I * I) * 97) mod Interfaces.Unsigned_64 (Q));
      end loop;
      return P;
   end Gen_Poly;

   --  Schoolbook negacyclic convolution in R_q (reference for Mul).
   procedure Mul_Schoolbook (A, B : in Poly; R : out Poly) is
   begin
      R := [others => 0];
      for I in A'Range loop
         for J in B'Range loop
            declare
               S : constant Natural := I + J;
            begin
               if S < N then
                  R (S) := Add_Mod (R (S), Mul_Mod (A (I), B (J)));
               else
                  R (S - N) := Sub_Mod (R (S - N), Mul_Mod (A (I), B (J)));
               end if;
            end;
         end loop;
      end loop;
   end Mul_Schoolbook;

   procedure Check_Poly_Equals (T    : in out Test;
                                A, B : in Poly;
                                Info : in String) is
   begin
      for I in A'Range loop
         if A (I) /= B (I) then
            T.Assert (False, Info & " at coefficient" & Integer'Image (I));
            return;
         end if;
      end loop;
      T.Assert (True, Info);
   end Check_Poly_Equals;

   procedure Add_Tests (Suite : in Util.Tests.Access_Test_Suite) is
   begin
      Caller.Add_Test (Suite, "Test Util.Encoders.MLKEM.Ring constants",
                       Test_Constants'Access);
      Caller.Add_Test (Suite, "Test Util.Encoders.MLKEM.Ring Montgomery reduction",
                       Test_Mont_Reduce'Access);
      Caller.Add_Test (Suite, "Test Util.Encoders.MLKEM.Ring NTT roundtrip",
                       Test_NTT_Roundtrip'Access);
      Caller.Add_Test (Suite, "Test Util.Encoders.MLKEM.Ring multiplication",
                       Test_Mul'Access);
      Caller.Add_Test (Suite, "Test Util.Encoders.MLKEM.Ring pointwise multiplication",
                       Test_Pointwise_Mul'Access);
   end Add_Tests;

   procedure Test_Constants (T : in out Test) is
   begin
      --  Coefficient arithmetic modulo q (N = 256, Q = 3329).
      T.Assert (Add_Mod (Q - 1, 2) = 1, "Add_Mod wraps around q");
      T.Assert (Add_Mod (Q - 1, 1) = 0, "Add_Mod q = 0");
      T.Assert (Sub_Mod (0, 1) = Q - 1, "Sub_Mod wraps around q");
      T.Assert (Sub_Mod (1, 1) = 0, "Sub_Mod identity");
      T.Assert (Mul_Mod (Q - 1, Q - 1) = 1, "(-1) * (-1) = 1 mod q");
      T.Assert (Mul_Mod (17, 17) = 289, "17 * 17 mod q");
      --  17 is a primitive 256-th root of unity: 17^128 = -1 mod q.
      declare
         R : Interfaces.Unsigned_32 := 1;
      begin
         for I in 1 .. 128 loop
            R := Mul_Mod (R, 17);
         end loop;
         T.Assert (R = Q - 1, "17^128 = -1 mod q");
      end;
   end Test_Constants;

   procedure Test_Mont_Reduce (T : in out Test) is
   begin
      --  Mont_Reduce (X * 2^32) = X mod q for X < q.
      for X in 0 .. Q - 1 loop
         if Mont_Reduce (Interfaces.Shift_Left (Interfaces.Unsigned_64 (X), 32)) /= X then
            T.Assert (False, "Mont_Reduce (X * 2^32) /= X");
            return;
         end if;
      end loop;
      T.Assert (True, "Mont_Reduce (X * 2^32) = X mod q");
      --  Mont_Reduce of a value in [0, q * 2^32) stays below q.
      T.Assert (Mont_Reduce (Interfaces.Shift_Left (Interfaces.Unsigned_64 (Q), 32) - 1) < Q,
                "Mont_Reduce result not reduced");
   end Test_Mont_Reduce;

   procedure Test_NTT_Roundtrip (T : in out Test) is
      P, R : Poly;
   begin
      for Seed in 1 .. 8 loop
         P := Gen_Poly (Seed);
         R := P;
         NTT (R);
         Inv_NTT (R);
         Check_Poly_Equals (T, P, R, "NTT/Inv_NTT roundtrip");
      end loop;
   end Test_NTT_Roundtrip;

   procedure Test_Mul (T : in out Test) is
      A, B, R, S : Poly;
   begin
      --  Multiplication by the identity polynomial.
      A := [others => 0];
      A (0) := 1;
      B := Gen_Poly (7);
      Mul (A, B, R);
      Check_Poly_Equals (T, B, R, "Mul by identity");

      --  NTT-based multiplication against the schoolbook negacyclic convolution.
      for Seed in 1 .. 4 loop
         A := Gen_Poly (Seed);
         B := Gen_Poly (Seed + 10);
         Mul (A, B, R);
         Mul_Schoolbook (A, B, S);
         Check_Poly_Equals (T, S, R, "Mul vs schoolbook");
      end loop;
   end Test_Mul;

   procedure Test_Pointwise_Mul (T : in out Test) is
      A, B, R, S : Poly;
   begin
      for Seed in 1 .. 4 loop
         A := Gen_Poly (Seed);
         B := Gen_Poly (Seed + 20);
         declare
            A_Hat : Poly := A;
            B_Hat : Poly := B;
            P     : Poly;
         begin
            NTT (A_Hat);
            NTT (B_Hat);
            Multiply_NTTs (A_Hat, B_Hat, P);
            Inv_NTT (P);
            Mul_Schoolbook (A, B, S);
            R := P;
         end;
         Check_Poly_Equals (T, S, R, "Multiply_NTTs vs schoolbook");
      end loop;
   end Test_Pointwise_Mul;

end Util.Encoders.MLKEM.Ring_Tests;
