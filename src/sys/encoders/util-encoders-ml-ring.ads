-----------------------------------------------------------------------
--  util-encoders-ml-ring -- Generic ring R_q = Z_q[X]/(X^256 + 1) with NTT
--  Copyright (C) 2026 Stephane Carrez
--  Written by Stephane Carrez (Stephane.Carrez@gmail.com)
--  SPDX-License-Identifier: Apache-2.0
-----------------------------------------------------------------------
with Interfaces;

--  The `Util.Encoders.ML.Ring` generic package implements the arithmetic
--  over the ring `R_q = Z_q[X]/(X^n + 1)` with `n = 256`, as used by the
--  module-lattice algorithms ML-DSA (FIPS 204) and ML-KEM (FIPS 203).
--  It is instantiated by each algorithm with its own modulus and twiddle
--  factors:
--
--  * `Util.Encoders.MLDSA.Ring`: q = 8380417, zeta = 1753 (FIPS 204),
--  * `Util.Encoders.MLKEM.Ring`: q = 3329, zeta = 17 (FIPS 203).
--
--  A polynomial is held as an array of 256 coefficients, each reduced in
--  [0, q).  The `NTT` procedure maps a polynomial to its NTT representation
--  (in bit-reversed order): in that domain, the ring multiplication is the
--  pointwise multiplication (`Pointwise_Mul`) and `Inv_NTT` maps back to
--  the normal representation.
--
--  All the arithmetic is written in pure Ada using 64-bit Montgomery
--  reduction (`Mont_Reduce`) for the products.
generic
   --  The modulus q (a prime such that q = 1 mod 512).
   Q_In     : in Interfaces.Unsigned_32;

   --  The primitive 512-th root of unity used by the NTT: zeta^256 = -1 mod q.
   Zeta_In  : in Interfaces.Unsigned_32;

   --  The inverse of N modulo q (used by the inverse NTT).
   N_INV_In : in Interfaces.Unsigned_32;

   --  -q^(-1) mod 2^32, used by the Montgomery reduction (addition form).
   QINV_In  : in Interfaces.Unsigned_32;

   --  Twiddle factors of the NTT in Montgomery form (256 entries).
   Zetas_In : in Zeta_Table;

package Util.Encoders.ML.Ring is

   use type Interfaces.Unsigned_32;

   --  Number of coefficients of a polynomial.
   N : constant := 256;

   --  The modulus q.
   Q : constant Interfaces.Unsigned_32 := Q_In;

   --  The primitive 512-th root of unity used by the NTT: zeta^256 = -1 mod q.
   Zeta : constant Interfaces.Unsigned_32 := Zeta_In;

   --  The inverse of N modulo q (used by the inverse NTT).
   N_INV : constant Interfaces.Unsigned_32 := N_INV_In;

   --  A coefficient of a polynomial, always reduced in [0, Q).
   subtype Coeff is Interfaces.Unsigned_32 range 0 .. Q - 1;

   --  A polynomial of the ring R_q = Z_q[X]/(X^256 + 1).
   type Poly is array (0 .. N - 1) of Interfaces.Unsigned_32;

   --  ------------------------------
   --  Coefficient arithmetic modulo q
   --  ------------------------------
   function Add_Mod (A, B : in Interfaces.Unsigned_32)
                     return Interfaces.Unsigned_32 with Inline_Always;

   function Sub_Mod (A, B : in Interfaces.Unsigned_32)
                     return Interfaces.Unsigned_32 with Inline_Always;

   --  Compute A * B mod q.
   function Mul_Mod (A, B : in Interfaces.Unsigned_32)
                     return Interfaces.Unsigned_32 with Inline_Always;

   --  Montgomery reduction: compute A * 2^-32 mod q, with 0 <= A < Q * 2^32.
   function Mont_Reduce (A : in Interfaces.Unsigned_64)
                         return Interfaces.Unsigned_32 with Inline_Always;

   --  ------------------------------
   --  Polynomial arithmetic
   --  ------------------------------
   --  R := A + B (coefficient-wise, modulo q).
   procedure Add (A, B : in Poly; R : out Poly);

   --  R := A - B (coefficient-wise, modulo q).
   procedure Sub (A, B : in Poly; R : out Poly);

   --  R := A * B in the ring R_q (negacyclic convolution), computed with
   --  the NTT.
   procedure Mul (A, B : in Poly; R : out Poly);

   --  ------------------------------
   --  Number Theoretic Transform
   --  ------------------------------
   --  Map the polynomial to its NTT representation.  The output coefficients
   --  are in bit-reversed order.
   procedure NTT (A : in out Poly);

   --  Inverse NTT: map a polynomial in NTT representation back to the normal
   --  representation.
   procedure Inv_NTT (A : in out Poly);

   --  Pointwise multiplication of two polynomials in NTT representation:
   --  R := A (*) B.  Equivalent to the ring multiplication of the
   --  corresponding polynomials followed by `Inv_NTT`.
   procedure Pointwise_Mul (A, B : in Poly; R : out Poly);

end Util.Encoders.ML.Ring;
