-----------------------------------------------------------------------
--  util-encoders-limbs -- 256-bit limb arithmetic (shared Montgomery toolbox)
--  Copyright (C) 2026 Stephane Carrez
--  Written by Stephane Carrez (Stephane.Carrez@gmail.com)
--  SPDX-License-Identifier: Apache-2.0
-----------------------------------------------------------------------

with Ada.Streams;
with Interfaces;

--  The `Util.Encoders.Limbs` package provides the common 256-bit unsigned
--  integer arithmetic used by the elliptic-curve packages (`Util.Encoders.P256`,
--  and the private `Util.Encoders.Curve25519` shared by Ed25519/X25519):
--
--  * `Limbs8` is a 256-bit number held as 8 little-endian 32-bit limbs and
--    `Wide17` is a 512-bit number (the product of two `Limbs8`),
--  * `Add`, `Sub`, `Ge`, `Is_Zero`, `Get_Bit` are the basic operations,
--  * `Mul_Wide` is the schoolbook 256x256 -> 512 multiplication,
--  * `Add_Mod`/`Sub_Mod` reduce modulo an odd 8-limb modulus,
--  * `Mont_Ctx`, `Redc`, `To_Mont`/`From_Mont`, `Mont_Mul` and `Mont_Exp`
--    implement the Montgomery multiplication for any odd 256-bit modulus,
--  * `From_Bytes`/`To_Bytes` convert from/to a 32-byte big-endian array.
private package Util.Encoders.Limbs with Preelaborate is

   --  A 32-bit limb.
   subtype Limb is Interfaces.Unsigned_32;

   --  A 256-bit unsigned integer held as little-endian 32-bit limbs.
   type Limbs8 is array (0 .. 7) of Limb;

   --  A 512-bit unsigned integer (the product of two Limbs8).
   type Wide17 is array (0 .. 16) of Limb;

   Zero : constant Limbs8 := [others => 0];
   One  : constant Limbs8 := [0 => 1, others => 0];

   --  Return True when all the limbs of A are zero.
   function Is_Zero (A : in Limbs8) return Boolean;

   --  Return True when A >= B.
   function Ge (A, B : in Limbs8) return Boolean;

   --  Return A + B modulo 2^256, with the carry out in **Carry**.
   function Add (A, B : in Limbs8; Carry : out Limb) return Limbs8;

   --  Return A - B modulo 2^256, with the borrow out in **Borrow**.
   function Sub (A, B : in Limbs8; Borrow : out Limb) return Limbs8;

   --  Return A * B as a 512-bit product (schoolbook multiplication on
   --  32-bit limbs with a 64-bit accumulator).
   function Mul_Wide (A, B : in Limbs8) return Wide17;

   --  Return the value of bit **I** (0 = least significant) of A.
   function Get_Bit (A : in Limbs8; I : in Natural) return Boolean;

   --  Return (A + B) mod M for an odd modulus M (one conditional subtraction).
   function Add_Mod (A, B, M : in Limbs8) return Limbs8;

   --  Return (A - B) mod M for an odd modulus M (one conditional addition).
   function Sub_Mod (A, B, M : in Limbs8) return Limbs8;

   --  ====================== Montgomery multiplication ======================
   --  Montgomery context for an odd 256-bit modulus M, with R = 2^256.
   type Mont_Ctx is record
      M      : Limbs8;   --  the modulus
      MPrime : Limb;      --  -M^-1 mod 2^32
      R2     : Limbs8;    --  R^2 mod M
      R_Mont : Limbs8;    --  R mod M (the Montgomery form of 1)
   end record;

   --  Build the Montgomery context of an odd modulus M.
   function Create_Mont_Ctx (M : in Limbs8) return Mont_Ctx;

   --  REDC: return T * R^-1 mod M with R = 2^256 and M odd (T < 2^512).
   function Redc (T : in Wide17; M : in Limbs8; MPrime : in Limb) return Limbs8;

   --  Return A * R mod M (enter the Montgomery domain).
   function To_Mont (A : in Limbs8; Ctx : in Mont_Ctx) return Limbs8;

   --  Return A * R^-1 mod M (leave the Montgomery domain).
   function From_Mont (A : in Limbs8; Ctx : in Mont_Ctx) return Limbs8;

   --  Return A * B * R^-1 mod M (Montgomery form in/out).
   function Mont_Mul (A, B : in Limbs8; Ctx : in Mont_Ctx) return Limbs8;

   --  Return A^E mod M where A is in Montgomery form and E in normal form;
   --  the result is in Montgomery form (square-and-multiply).
   function Mont_Exp (A, E : in Limbs8; Ctx : in Mont_Ctx) return Limbs8;

   --  ====================== Byte conversion (big-endian) ======================

   --  Convert a 32-byte big-endian array into a limb array (no reduction).
   function From_Bytes (Data : in Ada.Streams.Stream_Element_Array) return Limbs8;

   --  Convert a limb array into a 32-byte big-endian array.
   procedure To_Bytes (A : in Limbs8; Data : out Ada.Streams.Stream_Element_Array);

end Util.Encoders.Limbs;
