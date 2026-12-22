-----------------------------------------------------------------------
--  util-encoders-p256 -- NIST P-256 (secp256r1) field and curve arithmetic
--  Copyright (C) 2026 Stephane Carrez
--  Written by Stephane Carrez (Stephane.Carrez@gmail.com)
--  SPDX-License-Identifier: Apache-2.0
-----------------------------------------------------------------------

with Ada.Streams;
with Interfaces;
with Util.Encoders.Limbs;

--  The `Util.Encoders.P256` package provides the arithmetic over the NIST
--  P-256 prime field GF(p) (p = 2^256 - 2^224 + 2^192 + 2^96 - 1) and the
--  short-Weierstrass curve y^2 = x^3 - 3x + b used by ECDSA and ECDH
--  (secp256r1 / prime256v1, SEC 2).  It is written in pure Ada on top of the
--  shared 256-bit limb arithmetic of `Util.Encoders.Limbs` and uses
--  Montgomery multiplication for the modular reductions.
--
--  Field elements (`Fe`) are held in Montgomery form internally; the
--  `Fe_From_Bytes`/`Fe_To_Bytes` functions convert from/to 32-byte
--  big-endian representation.  Scalars (`Limbs8`) are held in normal form and
--  reduced modulo the curve order n with the `Sc_*` functions.  Points use
--  Jacobian coordinates.
private package Util.Encoders.P256 is

   --  A 256-bit unsigned integer held as little-endian 32-bit limbs.
   subtype Limbs8 is Util.Encoders.Limbs.Limbs8;

   --  A 512-bit product of two Limbs8.
   subtype Wide17 is Util.Encoders.Limbs.Wide17;

   --  A field element modulo p (Montgomery form internally).
   subtype Fe is Limbs8;

   --  P-256 parameters (normal form, little-endian 32-bit limbs).
   P       : constant Limbs8 := [16#FFFFFFFF#, 16#FFFFFFFF#, 16#FFFFFFFF#, 16#00000000#,
                                 16#00000000#, 16#00000000#, 16#00000001#, 16#FFFFFFFF#];
   N       : constant Limbs8 := [16#FC632551#, 16#F3B9CAC2#, 16#A7179E84#, 16#BCE6FAAD#,
                                 16#FFFFFFFF#, 16#FFFFFFFF#, 16#00000000#, 16#FFFFFFFF#];
   Curve_B : constant Limbs8 := [16#27D2604B#, 16#3BCE3C3E#, 16#CC53B0F6#, 16#651D06B0#,
                                 16#769886BC#, 16#B3EBBD55#, 16#AA3A93E7#, 16#5AC635D8#];
   Base_X  : constant Limbs8 := [16#D898C296#, 16#F4A13945#, 16#2DEB33A0#, 16#77037D81#,
                                 16#63A440F2#, 16#F8BCE6E5#, 16#E12C4247#, 16#6B17D1F2#];
   Base_Y  : constant Limbs8 := [16#37BF51F5#, 16#CBB64068#, 16#6B315ECE#, 16#2BCE3357#,
                                 16#7C0F9E16#, 16#8EE7EB4A#, 16#FE1A7F9B#, 16#4FE342E2#];
   P_Minus_2 : constant Limbs8 := [16#FFFFFFFD#, 16#FFFFFFFF#, 16#FFFFFFFF#, 16#00000000#,
                                   16#00000000#, 16#00000000#, 16#00000001#, 16#FFFFFFFF#];
   N_Minus_2 : constant Limbs8 := [16#FC63254F#, 16#F3B9CAC2#, 16#A7179E84#, 16#BCE6FAAD#,
                                   16#FFFFFFFF#, 16#FFFFFFFF#, 16#00000000#, 16#FFFFFFFF#];

   P_Ctx : constant Limbs.Mont_Ctx;
   N_Ctx : constant Limbs.Mont_Ctx;

   --  ====================== Field elements (mod p) ======================

   function Fe_Zero return Fe is ([others => 0]);
   function Fe_One return Fe is (P_Ctx.R_Mont);
   function Fe_Is_Zero (A : in Fe) return Boolean;
   function Fe_From_U64 (V : in Interfaces.Unsigned_64) return Fe;
   function Fe_Add (A, B : in Fe) return Fe is (Limbs.Add_Mod (A, B, P));
   function Fe_Sub (A, B : in Fe) return Fe is (Limbs.Sub_Mod (A, B, P));
   function Fe_Mul (A, B : in Fe) return Fe is (Limbs.Mont_Mul (A, B, P_Ctx));
   function Fe_Sqr (A : in Fe) return Fe is (Limbs.Mont_Mul (A, A, P_Ctx));
   function Fe_Inv (A : in Fe) return Fe is (Limbs.Mont_Exp (A, P_Minus_2, P_Ctx));

   --  Convert a field element into a 32-byte big-endian array.
   procedure Fe_To_Bytes (A : in Fe; Data : out Ada.Streams.Stream_Element_Array);

   --  ====================== Scalars (mod n, normal form) ======================

   --  Convert a 32-byte big-endian array into a limb array (no reduction).
   function Limbs8_From_Bytes (Data : in Ada.Streams.Stream_Element_Array) return Limbs8
     renames Util.Encoders.Limbs.From_Bytes;

   --  Convert a limb array into a 32-byte big-endian array.
   procedure Limbs8_To_Bytes (A : in Limbs8; Data : out Ada.Streams.Stream_Element_Array)
     renames Util.Encoders.Limbs.To_Bytes;

   function Sc_Reduce (A : in Limbs8) return Limbs8;   --  A mod n
   function Sc_Add (A, B : in Limbs8) return Limbs8 is (Limbs.Add_Mod (A, B, N));
   function Sc_Sub (A, B : in Limbs8) return Limbs8 is (Limbs.Sub_Mod (A, B, N));
   function Sc_Mul (A, B : in Limbs8) return Limbs8 is
     (Limbs.From_Mont (Limbs.Mont_Mul (Limbs.To_Mont (A, N_Ctx),
      Limbs.To_Mont (B, N_Ctx), N_Ctx), N_Ctx));    --  (A * B) mod n
   function Sc_Inv (A : in Limbs8) return Limbs8 is
     (Limbs.From_Mont (Limbs.Mont_Exp (Limbs.To_Mont (A, N_Ctx), N_Minus_2, N_Ctx), N_Ctx));
   --  A^-1 mod n
   function Sc_Is_Zero (A : in Limbs8) return Boolean;
   function Sc_Ge (A, B : in Limbs8) return Boolean is (Limbs.Ge (A, B));   --  A >= B
   function Sc_Is_Valid (A : in Limbs8) return Boolean is
     (not Sc_Is_Zero (A) and then not Limbs.Ge (A, N));  --  1 <= A < n

   --  Convert a 32-byte big-endian array into a field element.
   function Fe_From_Bytes (Data : in Ada.Streams.Stream_Element_Array) return Fe is
     (Limbs.To_Mont (Limbs8_From_Bytes (Data), P_Ctx));

   --  ====================== Curve points (Jacobian coordinates) ======================

   type Point is record
      X, Y, Z : Fe;   --  affine x = X/Z^2, y = Y/Z^3; Z = 0 means infinity
   end record;

   function Point_Identity return Point;
   function Point_Is_Infinity (P : in Point) return Boolean;
   function Point_Double (P : in Point) return Point;
   function Point_Add (P, Q : in Point) return Point;

   --  Return k * P (k in normal form, 256 bits).
   function Scalar_Mult (K : in Limbs8; P : in Point) return Point;

   --  The P-256 base point G.
   function Base_Point return Point;

   --  Return True if the point satisfies the curve equation.
   function Point_On_Curve (P : in Point) return Boolean;

   --  Encode the point as 65 bytes: 0x04 || X || Y (uncompressed).
   --  Raises **Encoding_Error** for the point at infinity.
   function Point_Encode (P : in Point) return Ada.Streams.Stream_Element_Array;

   --  Decode a 33-byte (compressed: 0x02/0x03 || X) or 65-byte (uncompressed:
   --  0x04 || X || Y) point encoding.
   --  Raises **Encoding_Error** if the encoding is invalid or not on the curve.
   function Point_Decode (Data : in Ada.Streams.Stream_Element_Array) return Point;

private

   P_Ctx : constant Limbs.Mont_Ctx := Limbs.Create_Mont_Ctx (P);
   N_Ctx : constant Limbs.Mont_Ctx := Limbs.Create_Mont_Ctx (N);

end Util.Encoders.P256;
