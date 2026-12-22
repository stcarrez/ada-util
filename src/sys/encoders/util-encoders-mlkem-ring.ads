-----------------------------------------------------------------------
--  util-encoders-mlkem-ring -- Polynomial ring arithmetic for ML-KEM (FIPS 203)
--  Copyright (C) 2026 Stephane Carrez
--  Written by Stephane Carrez (Stephane.Carrez@gmail.com)
--  SPDX-License-Identifier: Apache-2.0
-----------------------------------------------------------------------
with Interfaces;

--  The `Util.Encoders.MLKEM.Ring` package implements the ring
--  R_q = Z_q[X]/(X^256 + 1) used by ML-KEM (FIPS 203), with n = 256
--  coefficients, the modulus q = 3329 and the primitive 256-th root of unity
--  zeta = 17 (17^128 = -1 mod 3329).  Because 512 does not divide q-1, the
--  full NTT does not exist for this modulus: ML-KEM uses the *incomplete* NTT
--  of FIPS 203 (7 stages), where the ring multiplication in the NTT domain is
--  the pointwise multiplication of coefficient pairs with a twiddle factor
--  (`Multiply_NTTs`).  This is different from the full NTT used by ML-DSA
--  (see `Util.Encoders.ML.Ring`), so this package is standalone rather than
--  an instantiation of that generic package.
--
--  Coefficients are kept in normal form in [0, q).  The twiddle factors are
--  held in Montgomery form (multiplied by 2^32 mod q) and the butterfly
--  products use the 64-bit Montgomery reduction (`Mont_Reduce`).
private package Util.Encoders.MLKEM.Ring with Preelaborate => False is

   use type Interfaces.Unsigned_32;

   N : constant := 256;

   --  The modulus q = 3329.
   Q : constant Interfaces.Unsigned_32 := 3329;

   --  A polynomial of 256 coefficients in [0, q).
   type Poly is array (0 .. N - 1) of Interfaces.Unsigned_32;

   function Add_Mod (A, B : in Interfaces.Unsigned_32) return Interfaces.Unsigned_32;
   function Sub_Mod (A, B : in Interfaces.Unsigned_32) return Interfaces.Unsigned_32;
   function Mul_Mod (A, B : in Interfaces.Unsigned_32) return Interfaces.Unsigned_32;

   --  Montgomery reduction: compute A * 2^-32 mod q, with 0 <= A < Q * 2^32.
   function Mont_Reduce (A : in Interfaces.Unsigned_64) return Interfaces.Unsigned_32;

   --  R := A + B (coefficient-wise, modulo q).
   procedure Add (A, B : in Poly; R : out Poly);

   --  R := A - B (coefficient-wise, modulo q).
   procedure Sub (A, B : in Poly; R : out Poly);

   --  Map the polynomial to its NTT representation (FIPS 203, Algorithm 9,
   --  the incomplete NTT with 7 stages; the output is in bit-reversed order
   --  grouped in pairs).
   procedure NTT (A : in out Poly);

   --  Map a polynomial in NTT representation back to the normal
   --  representation (FIPS 203, Algorithm 10).
   procedure Inv_NTT (A : in out Poly);

   --  R := A (*) B where A and B are in NTT representation (FIPS 203,
   --  MultiplyNTTs): pointwise multiplication of the 128 pairs with the
   --  twiddle factors zetas[64 + i].
   procedure Multiply_NTTs (A, B : in Poly; R : out Poly);

   --  R := A * B in the ring R_q = Z_q[X]/(X^256 + 1), computed with the NTT.
   procedure Mul (A, B : in Poly; R : out Poly);

end Util.Encoders.MLKEM.Ring;
