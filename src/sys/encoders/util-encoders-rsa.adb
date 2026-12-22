-----------------------------------------------------------------------
--  util-encoders-rsa -- RSA signing and encryption (RFC 8017) in pure Ada
--  Copyright (C) 2026 Stephane Carrez
--  Written by Stephane Carrez (Stephane.Carrez@gmail.com)
--  SPDX-License-Identifier: Apache-2.0
-----------------------------------------------------------------------

with Util.Encoders.SHA256;
with Util.Encoders.SHA512;
with Util.Encoders.DER;

package body Util.Encoders.RSA is

   use type Interfaces.Unsigned_32;
   use type Interfaces.Unsigned_64;

   subtype Byte is Ada.Streams.Stream_Element;

   --  Read the DER version INTEGER and check that it is 0 (two-prime RSA).
   procedure Check_Version (Data : in Ada.Streams.Stream_Element_Array;
                            Pos  : in out Ada.Streams.Stream_Element_Offset);

   --  Check that the algorithm OID at <b>Pos</b> is rsaEncryption.
   procedure Check_RSA_OID (Data : in Ada.Streams.Stream_Element_Array;
                            Pos  : in out Ada.Streams.Stream_Element_Offset);

   --  Parse a PKCS#1 RSAPrivateKey: SEQUENCE { INTEGER version, n, e, d, ... }.
   --  Only the modulus N and the private exponent D are used.
   function Parse_RSA_Private_Key (Data : in Ada.Streams.Stream_Element_Array)
                                   return Private_Key;

   --  Parse a PKCS#1 RSAPublicKey: SEQUENCE { INTEGER n, INTEGER e }.
   function Parse_RSA_Public_Key (Data : in Ada.Streams.Stream_Element_Array)
                                  return Public_Key;

   procedure Normalize (X : in out Big);
   function Cmp (A, B : in Big) return Integer;
   function Bit_Length32 (V : in Limb) return Natural;
   function Bit_Length (X : in Big) return Natural;
   function Get_Bit (X : in Big; I : in Natural) return Boolean;
   function Add (A, B : in Big) return Wide;
   function Sub (A, B : in Big) return Big;
   function Cmp_Wide (A : in Wide; B : in Big) return Integer;
   function To_Big (A : in Wide) return Big;
   function Sub_Wide (A : in Wide; B : in Big) return Big;
   function Mul (A, B : in Big) return Wide;
   function Mont_NPrime (N : in Big) return Limb;
   function Add_Mod (A, B, N : in Big) return Big;
   function Mont_R2 (N : in Big) return Big;
   function Redc (T : in Wide; N : in Big; NPrime : in Limb) return Big;
   function Mont_Mul (A, B, N : in Big; NPrime : in Limb) return Big;
   function From_Mont (A, N : in Big; Ctx : in Mont_Ctx) return Big;
   function Mod_Exp (B, E, N : in Big; Ctx : in Mont_Ctx) return Big;
   function OS2IP (Data : in Ada.Streams.Stream_Element_Array) return Big;
   procedure I2OSP (X : in Big; Data : out Ada.Streams.Stream_Element_Array);
   procedure Skip_Params (Data    : in Ada.Streams.Stream_Element_Array;
                          Pos     : in out Ada.Streams.Stream_Element_Offset;
                          Alg_End : in Ada.Streams.Stream_Element_Offset);
   procedure Clear (X : in out Big);
   procedure Load_Modulus (N    : in Ada.Streams.Stream_Element_Array;
                           Key  : out Big;
                           Ctx  : out Mont_Ctx);
   function EMSA_PKCS1 (Message : in Ada.Streams.Stream_Element_Array;
                        Hash    : in Hash_Id;
                        K       : in Natural) return Ada.Streams.Stream_Element_Array;
   function EMSA_Encode (Prefix : in Ada.Streams.Stream_Element_Array;
                         H      : in Ada.Streams.Stream_Element_Array;
                         K      : in Natural) return Ada.Streams.Stream_Element_Array;

   --  ====================== Big unsigned integers ======================
   --  A Big number is an array of little-endian 32-bit limbs with a length.

   procedure Normalize (X : in out Big) is
   begin
      while X.Len > 0 and then X.L (X.Len - 1) = 0 loop
         X.Len := X.Len - 1;
      end loop;
   end Normalize;

   function Big_One return Big is
     (L => [0 => 1, others => 0], Len => 1);

   --  Compare two big numbers: returns -1, 0 or 1.
   function Cmp (A, B : in Big) return Integer is
   begin
      if A.Len < B.Len then
         return -1;
      elsif A.Len > B.Len then
         return 1;
      end if;
      for I in reverse 0 .. A.Len - 1 loop
         if A.L (I) < B.L (I) then
            return -1;
         elsif A.L (I) > B.L (I) then
            return 1;
         end if;
      end loop;
      return 0;
   end Cmp;

   function Bit_Length32 (V : in Limb) return Natural is
      R : Natural := 0;
      W : Limb := V;
   begin
      while W /= 0 loop
         R := R + 1;
         W := Interfaces.Shift_Right (W, 1);
      end loop;
      return R;
   end Bit_Length32;

   --  Number of significant bits of a big number.
   function Bit_Length (X : in Big) return Natural is
   begin
      if X.Len = 0 then
         return 0;
      end if;
      return 32 * (X.Len - 1) + Bit_Length32 (X.L (X.Len - 1));
   end Bit_Length;

   --  Return the value of bit I (0 = least significant bit).
   function Get_Bit (X : in Big; I : in Natural) return Boolean is
   begin
      if I / 32 >= X.Len then
         return False;
      end if;
      return (X.L (I / 32) and Interfaces.Shift_Left (1, I mod 32)) /= 0;
   end Get_Bit;

   --  Wide := A + B.
   function Add (A, B : in Big) return Wide is
      R : Wide;
      C : Interfaces.Unsigned_64 := 0;
   begin
      R.Len := Natural'Max (A.Len, B.Len);
      for I in 0 .. R.Len - 1 loop
         declare
            Av : constant Limb := (if I < A.Len then A.L (I) else 0);
            Bv : constant Limb := (if I < B.Len then B.L (I) else 0);
            S  : constant Interfaces.Unsigned_64
              := Interfaces.Unsigned_64 (Av) + Interfaces.Unsigned_64 (Bv) + C;
         begin
            R.L (I) := Limb (S and 16#FFFF_FFFF#);
            C := Interfaces.Shift_Right (S, 32);
         end;
      end loop;
      if C /= 0 then
         R.L (R.Len) := Limb (C);
         R.Len := R.Len + 1;
      end if;
      return R;
   end Add;

   --  Return A - B, requires A >= B.
   function Sub (A, B : in Big) return Big is
      R      : Big;
      Borrow : Interfaces.Unsigned_64 := 0;
   begin
      R.Len := A.Len;
      for I in 0 .. A.Len - 1 loop
         declare
            Bv : constant Limb := (if I < B.Len then B.L (I) else 0);
            Ai : constant Interfaces.Unsigned_64 := Interfaces.Unsigned_64 (A.L (I));
            Bi : constant Interfaces.Unsigned_64 := Interfaces.Unsigned_64 (Bv) + Borrow;
         begin
            if Ai >= Bi then
               R.L (I) := Limb (Ai - Bi);
               Borrow := 0;
            else
               R.L (I) := Limb (Ai + 16#1_0000_0000# - Bi);
               Borrow := 1;
            end if;
         end;
      end loop;
      Normalize (R);
      return R;
   end Sub;

   --  Compare a wide number with a big number.
   function Cmp_Wide (A : in Wide; B : in Big) return Integer is
   begin
      if A.Len < B.Len then
         return -1;
      elsif A.Len > B.Len then
         return 1;
      end if;
      for I in reverse 0 .. A.Len - 1 loop
         if A.L (I) < B.L (I) then
            return -1;
         elsif A.L (I) > B.L (I) then
            return 1;
         end if;
      end loop;
      return 0;
   end Cmp_Wide;

   --  Return the wide number A as a big number (A.Len must fit in a Big).
   function To_Big (A : in Wide) return Big is
      R : Big;
   begin
      for I in 0 .. A.Len - 1 loop
         R.L (I) := A.L (I);
      end loop;
      R.Len := A.Len;
      Normalize (R);
      return R;
   end To_Big;

   --  Return A - B as a big number, requires A >= B (A is wide, B is big).
   function Sub_Wide (A : in Wide; B : in Big) return Big is
      R      : Big;
      Borrow : Interfaces.Unsigned_64 := 0;
   begin
      R.Len := A.Len;
      for I in 0 .. A.Len - 1 loop
         declare
            Bv : constant Limb := (if I < B.Len then B.L (I) else 0);
            Ai : constant Interfaces.Unsigned_64 := Interfaces.Unsigned_64 (A.L (I));
            Bi : constant Interfaces.Unsigned_64 := Interfaces.Unsigned_64 (Bv) + Borrow;
         begin
            if Ai >= Bi then
               R.L (I) := Limb (Ai - Bi);
               Borrow := 0;
            else
               R.L (I) := Limb (Ai + 16#1_0000_0000# - Bi);
               Borrow := 1;
            end if;
         end;
      end loop;
      Normalize (R);
      return R;
   end Sub_Wide;

   --  Wide := A * B (schoolbook multiplication).
   function Mul (A, B : in Big) return Wide is
      R : Wide := (L => [others => 0], Len => 0);
   begin
      for I in 0 .. A.Len - 1 loop
         declare
            Ai : constant Interfaces.Unsigned_64 := Interfaces.Unsigned_64 (A.L (I));
            C  : Interfaces.Unsigned_64 := 0;
            K  : Natural;
         begin
            for J in 0 .. B.Len - 1 loop
               declare
                  T : constant Interfaces.Unsigned_64
                    := Interfaces.Unsigned_64 (R.L (I + J))
                    + Ai * Interfaces.Unsigned_64 (B.L (J)) + C;
               begin
                  R.L (I + J) := Limb (T and 16#FFFF_FFFF#);
                  C := Interfaces.Shift_Right (T, 32);
               end;
            end loop;
            K := I + B.Len;
            while C /= 0 loop
               declare
                  T : constant Interfaces.Unsigned_64
                    := Interfaces.Unsigned_64 (R.L (K)) + C;
               begin
                  R.L (K) := Limb (T and 16#FFFF_FFFF#);
                  C := Interfaces.Shift_Right (T, 32);
                  K := K + 1;
               end;
            end loop;
         end;
      end loop;
      R.Len := A.Len + B.Len;
      while R.Len > 0 and then R.L (R.Len - 1) = 0 loop
         R.Len := R.Len - 1;
      end loop;
      return R;
   end Mul;

   --  Return (A + B) mod N.
   function Add_Mod (A, B, N : in Big) return Big is
      T : constant Wide := Add (A, B);
   begin
      if Cmp_Wide (T, N) >= 0 then
         return Sub_Wide (T, N);
      else
         return To_Big (T);
      end if;
   end Add_Mod;

   --  ====================== Montgomery multiplication ======================
   --  The modulus N must be odd.  R = 2^(32k) with k the number of limbs of N.

   --  Return -N^-1 mod 2^32 (Newton iteration).
   function Mont_NPrime (N : in Big) return Limb is
      X : Limb := 1;
   begin
      for I in 1 .. 5 loop
         X := X * (2 - N.L (0) * X);
      end loop;
      return -X;
   end Mont_NPrime;

   --  Return R^2 mod N by doubling 1 64*k times modulo N.
   function Mont_R2 (N : in Big) return Big is
      R : Big := Big_One;
   begin
      for I in 1 .. 64 * N.Len loop
         R := Add_Mod (R, R, N);
      end loop;
      return R;
   end Mont_R2;

   --  REDC: return T * R^-1 mod N, requires T < N * R and N odd.
   function Redc (T : in Wide; N : in Big; NPrime : in Limb) return Big is
      K : constant Natural := N.Len;
      W : Wide := (L => [others => 0], Len => 2 * K + 1);
      C : Interfaces.Unsigned_64;
      R : Big;
   begin
      W.L (0 .. T.Len - 1) := T.L (0 .. T.Len - 1);
      --  At each limb I, add M * N shifted by I limbs with M chosen so that
      --  limb I of W becomes zero:  M = W.L (I) * NPrime mod 2^32.
      for I in 0 .. K - 1 loop
         declare
            M : constant Limb := W.L (I) * NPrime;  --  mod 2^32 by wrap around
            J : Natural;
         begin
            C := 0;
            for J in 0 .. K - 1 loop
               declare
                  S : constant Interfaces.Unsigned_64
                    := Interfaces.Unsigned_64 (W.L (I + J))
                    + Interfaces.Unsigned_64 (M) * Interfaces.Unsigned_64 (N.L (J)) + C;
               begin
                  W.L (I + J) := Limb (S and 16#FFFF_FFFF#);
                  C := Interfaces.Shift_Right (S, 32);
               end;
            end loop;
            J := I + K;
            while C /= 0 loop
               declare
                  S : constant Interfaces.Unsigned_64 := Interfaces.Unsigned_64 (W.L (J)) + C;
               begin
                  W.L (J) := Limb (S and 16#FFFF_FFFF#);
                  C := Interfaces.Shift_Right (S, 32);
                  J := J + 1;
               end;
            end loop;
         end;
      end loop;
      --  the low K limbs are now zero: the result is W shifted right by K limbs
      R.Len := K + 1;
      for I in 0 .. K loop
         R.L (I) := W.L (K + I);
      end loop;
      Normalize (R);
      --  the result is < 2N, reduce it once
      if Cmp (R, N) >= 0 then
         return Sub (R, N);
      end if;
      return R;
   end Redc;

   --  Return A * B * R^-1 mod N (Montgomery multiplication).
   function Mont_Mul (A, B, N : in Big; NPrime : in Limb) return Big is
     (Redc (Mul (A, B), N, NPrime));

   --  Convert A into the Montgomery domain: A * R mod N.
   function To_Mont (A, N : in Big; Ctx : in Mont_Ctx) return Big is
     (Redc (Mul (A, Ctx.R2), N, Ctx.NPrime));

   --  Convert A back from the Montgomery domain: A * R^-1 mod N.
   function From_Mont (A, N : in Big; Ctx : in Mont_Ctx) return Big is
      T : Wide := (L => [others => 0], Len => A.Len + 1);
   begin
      for I in 0 .. A.Len - 1 loop
         T.L (I) := A.L (I);
      end loop;
      return Redc (T, N, Ctx.NPrime);
   end From_Mont;

   --  Return B^E mod N (square-and-multiply in the Montgomery domain).
   function Mod_Exp (B, E, N : in Big; Ctx : in Mont_Ctx) return Big is
      Result : Big := To_Mont (Big_One, N, Ctx);
      Base   : constant Big := To_Mont (B, N, Ctx);
      Bits   : constant Natural := Bit_Length (E);
   begin
      for I in reverse 0 .. Bits - 1 loop
         Result := Mont_Mul (Result, Result, N, Ctx.NPrime);
         if Get_Bit (E, I) then
            Result := Mont_Mul (Result, Base, N, Ctx.NPrime);
         end if;
      end loop;
      return From_Mont (Result, N, Ctx);
   end Mod_Exp;

   --  ====================== OS2IP / I2OSP (RFC 8017 section 4) ======================

   --  Convert a big-endian byte array into a big number (OS2IP).
   function OS2IP (Data : in Ada.Streams.Stream_Element_Array) return Big is
      R : Big;
   begin
      for I in Data'Range loop
         declare
            Byte_Index : constant Natural := Natural (Data'Last - I);  --  0 = least significant
            Limb_Index : constant Natural := Byte_Index / 4;
            Shift      : constant Natural := (Byte_Index mod 4) * 8;
         begin
            R.L (Limb_Index) := R.L (Limb_Index)
              or Interfaces.Shift_Left (Limb (Data (I)), Shift);
         end;
      end loop;
      R.Len := (Data'Length + 3) / 4;
      Normalize (R);
      return R;
   end OS2IP;

   --  Convert a big number into a big-endian byte array of K bytes (I2OSP).
   procedure I2OSP (X : in Big; Data : out Ada.Streams.Stream_Element_Array) is
   begin
      Data := [others => 0];
      for I in reverse Data'Range loop
         declare
            Byte_Index : constant Natural := Natural (Data'Last - I);  --  0 = least significant
            Limb_Index : constant Natural := Byte_Index / 4;
            Shift      : constant Natural := (Byte_Index mod 4) * 8;
            V          : constant Limb
              := (if Limb_Index < X.Len
                  then Interfaces.Shift_Right (X.L (Limb_Index), Shift)
                  else 0);
         begin
            Data (I) := Byte (V and 16#FF#);
         end;
      end loop;
   end I2OSP;

   --  ====================== EMSA-PKCS1-v1_5 (RFC 8017 section 9.2) ======================

   --  DER DigestInfo prefix for SHA-256 (RFC 8017 section 9.2 note 1).
   SHA256_DigestInfo : constant Ada.Streams.Stream_Element_Array (1 .. 19) :=
     [16#30#, 16#31#, 16#30#, 16#0D#, 16#06#, 16#09#, 16#60#, 16#86#,
      16#48#, 16#01#, 16#65#, 16#03#, 16#04#, 16#02#, 16#01#, 16#05#,
      16#00#, 16#04#, 16#20#];

   --  DER DigestInfo prefix for SHA-512.
   SHA512_DigestInfo : constant Ada.Streams.Stream_Element_Array (1 .. 19) :=
     [16#30#, 16#51#, 16#30#, 16#0D#, 16#06#, 16#09#, 16#60#, 16#86#,
      16#48#, 16#01#, 16#65#, 16#03#, 16#04#, 16#02#, 16#03#, 16#05#,
      16#00#, 16#04#, 16#40#];

   --  Build the encoded message EM = 00 || 01 || PS || 00 || T of K bytes
   --  where T is the DER DigestInfo of the hash.
   function EMSA_Encode (Prefix : in Ada.Streams.Stream_Element_Array;
                         H      : in Ada.Streams.Stream_Element_Array;
                         K      : in Natural) return Ada.Streams.Stream_Element_Array is
      T  : Ada.Streams.Stream_Element_Array
        (1 .. Ada.Streams.Stream_Element_Offset (Prefix'Length + H'Length));
      EM : Ada.Streams.Stream_Element_Array
        (1 .. Ada.Streams.Stream_Element_Offset (K));
      J  : Ada.Streams.Stream_Element_Offset := 1;
   begin
      if K < Natural (T'Length) + 11 then
         raise Encoding_Error with "RSA modulus too small for the hash function";
      end if;
      for I in Prefix'Range loop
         T (J) := Prefix (I);
         J := J + 1;
      end loop;
      for I in H'Range loop
         T (J) := H (I);
         J := J + 1;
      end loop;
      EM (1) := 0;
      EM (2) := 1;
      for I in 3 .. K - Natural (T'Length) - 1 loop
         EM (Ada.Streams.Stream_Element_Offset (I)) := 16#FF#;
      end loop;
      EM (Ada.Streams.Stream_Element_Offset (K - Natural (T'Length))) := 0;
      J := Ada.Streams.Stream_Element_Offset (K - Natural (T'Length) + 1);
      for I in T'Range loop
         EM (J) := T (I);
         J := J + 1;
      end loop;
      return EM;
   end EMSA_Encode;

   --  Compute the EMSA-PKCS1-v1_5 encoding of the message hash with K bytes.
   function EMSA_PKCS1 (Message : in Ada.Streams.Stream_Element_Array;
                        Hash    : in Hash_Id;
                        K       : in Natural) return Ada.Streams.Stream_Element_Array is
   begin
      case Hash is
         when SHA_256 =>
            declare
               C : Util.Encoders.SHA256.Context;
               H : Util.Encoders.SHA256.Hash_Array;
            begin
               Util.Encoders.SHA256.Update (C, Message);
               Util.Encoders.SHA256.Finish (C, H);
               return EMSA_Encode (SHA256_DigestInfo, H, K);
            end;
         when SHA_512 =>
            declare
               C : Util.Encoders.SHA512.Context;
               H : Util.Encoders.SHA512.Hash_Array;
            begin
               Util.Encoders.SHA512.Update (C, Message);
               Util.Encoders.SHA512.Finish (C, H);
               return EMSA_Encode (SHA512_DigestInfo, H, K);
            end;
      end case;
   end EMSA_PKCS1;

   --  ====================== Key loading ======================

   --  Load the modulus and build the Montgomery context.
   procedure Load_Modulus (N    : in Ada.Streams.Stream_Element_Array;
                           Key  : out Big;
                           Ctx  : out Mont_Ctx) is
   begin
      if N'Length = 0 or else N'Length > Max_Modulus_Size then
         raise Encoding_Error with "Invalid RSA modulus size";
      end if;
      Key := OS2IP (N);
      if Key.Len = 0 or else (Key.L (0) and 1) = 0 then
         raise Encoding_Error with "RSA modulus must be a positive odd number";
      end if;
      Ctx.NPrime := Mont_NPrime (Key);
      Ctx.R2 := Mont_R2 (Key);
   end Load_Modulus;

   function Load_Public_Key (N : in Ada.Streams.Stream_Element_Array;
                             E : in Ada.Streams.Stream_Element_Array) return Public_Key is
      Key : Public_Key;
   begin
      Load_Modulus (N, Key.N, Key.Ctx);
      Key.E := OS2IP (E);
      return Key;
   end Load_Public_Key;

   function Load_Private_Key (N : in Ada.Streams.Stream_Element_Array;
                              D : in Ada.Streams.Stream_Element_Array) return Private_Key is
   begin
      return Key : Private_Key do
         Load_Modulus (N, Key.N, Key.Ctx);
         Key.D := OS2IP (D);
      end return;
   end Load_Private_Key;

   function Key_Length (Key : in Public_Key) return Ada.Streams.Stream_Element_Offset is
   begin
      return Ada.Streams.Stream_Element_Offset ((Bit_Length (Key.N) + 7) / 8);
   end Key_Length;

   function Key_Length (Key : in Private_Key) return Ada.Streams.Stream_Element_Offset is
   begin
      return Ada.Streams.Stream_Element_Offset ((Bit_Length (Key.N) + 7) / 8);
   end Key_Length;

   --  Clear the content of a big number.
   procedure Clear (X : in out Big) is
   begin
      X.L := [others => 0];
      X.Len := 0;
   end Clear;

   overriding
   procedure Finalize (Object : in out Private_Key) is
   begin
      Clear (Object.N);
      Clear (Object.D);
      Clear (Object.Ctx.R2);
      Object.Ctx.NPrime := 0;
   end Finalize;

   --  ====================== DER (ASN.1) encoded keys ======================
   --  The DER reader recognizes the PKCS#1 (RFC 8017 appendix A) key structures
   --  as well as the PKCS#8 PrivateKeyInfo and X.509 SubjectPublicKeyInfo
   --  wrappers that carry them.

   --  DER OID 1.2.840.113549.1.1.1 (rsaEncryption).
   RSA_Encryption_OID : constant Ada.Streams.Stream_Element_Array
     := [16#2A#, 16#86#, 16#48#, 16#86#, 16#F7#, 16#0D#, 16#01#, 16#01#, 16#01#];

   --  Read the DER version INTEGER and check that it is 0 (two-prime RSA).
   procedure Check_Version (Data : in Ada.Streams.Stream_Element_Array;
                            Pos  : in out Ada.Streams.Stream_Element_Offset) is
      V : constant Ada.Streams.Stream_Element_Array := DER.Get_Integer (Data, Pos);
   begin
      if V'Length /= 1 or else V (V'First) /= 0 then
         raise Encoding_Error with "Unsupported RSA key version";
      end if;
   end Check_Version;

   --  Skip the AlgorithmIdentifier parameters (NULL or any other TLV).
   procedure Skip_Params (Data    : in Ada.Streams.Stream_Element_Array;
                          Pos     : in out Ada.Streams.Stream_Element_Offset;
                          Alg_End : in Ada.Streams.Stream_Element_Offset) is
      Tag : Byte;
      Len : Ada.Streams.Stream_Element_Offset;
   begin
      if Pos <= Alg_End then
         DER.Get_Header (Data, Pos, Tag, Len);
         Pos := Pos + Len;
      end if;
   end Skip_Params;

   --  Check that the algorithm OID at <b>Pos</b> is rsaEncryption.
   procedure Check_RSA_OID (Data : in Ada.Streams.Stream_Element_Array;
                            Pos  : in out Ada.Streams.Stream_Element_Offset) is
      Tag : Byte;
      Len : Ada.Streams.Stream_Element_Offset;
   begin
      DER.Get_Header (Data, Pos, Tag, Len);
      if Tag /= 16#06# or else Data (Pos .. Pos + Len - 1) /= RSA_Encryption_OID then
         raise Encoding_Error with "Not an RSA key (unsupported algorithm OID)";
      end if;
      Pos := Pos + Len;
   end Check_RSA_OID;

   --  Parse a PKCS#1 RSAPublicKey: SEQUENCE { INTEGER n, INTEGER e }.
   function Parse_RSA_Public_Key (Data : in Ada.Streams.Stream_Element_Array)
                                  return Public_Key is
      Pos : Ada.Streams.Stream_Element_Offset := Data'First;
      Tag : Byte;
      Len : Ada.Streams.Stream_Element_Offset;
   begin
      DER.Get_Header (Data, Pos, Tag, Len);
      if Tag /= 16#30# then
         raise Encoding_Error with "Invalid RSAPublicKey: expected SEQUENCE";
      end if;
      declare
         N : constant Ada.Streams.Stream_Element_Array := DER.Get_Integer (Data, Pos);
         E : constant Ada.Streams.Stream_Element_Array := DER.Get_Integer (Data, Pos);
      begin
         if Pos <= Data'Last then
            raise Encoding_Error with "Trailing data in RSAPublicKey";
         end if;
         if E'Length = 0 then
            raise Encoding_Error with "Invalid RSAPublicKey: empty exponent";
         end if;
         return Load_Public_Key (N, E);
      end;
   end Parse_RSA_Public_Key;

   --  Parse a PKCS#1 RSAPrivateKey: SEQUENCE { INTEGER version, n, e, d, ... }.
   --  Only the modulus N and the private exponent D are used.
   function Parse_RSA_Private_Key (Data : in Ada.Streams.Stream_Element_Array)
                                   return Private_Key is
      Pos : Ada.Streams.Stream_Element_Offset := Data'First;
      Tag : Byte;
      Len : Ada.Streams.Stream_Element_Offset;
   begin
      DER.Get_Header (Data, Pos, Tag, Len);
      if Tag /= 16#30# then
         raise Encoding_Error with "Invalid RSAPrivateKey: expected SEQUENCE";
      end if;
      Check_Version (Data, Pos);
      declare
         N : constant Ada.Streams.Stream_Element_Array := DER.Get_Integer (Data, Pos);
         E : constant Ada.Streams.Stream_Element_Array := DER.Get_Integer (Data, Pos);
         D : constant Ada.Streams.Stream_Element_Array := DER.Get_Integer (Data, Pos);
      begin
         if E'Length = 0 then
            raise Encoding_Error with "Invalid RSAPrivateKey: empty exponent";
         end if;
         return Load_Private_Key (N, D);
      end;
   end Parse_RSA_Private_Key;

   function Load_Public_Key (Data : in Ada.Streams.Stream_Element_Array) return Public_Key is
      Pos : Ada.Streams.Stream_Element_Offset := Data'First;
      Tag : Byte;
      Len : Ada.Streams.Stream_Element_Offset;
   begin
      DER.Get_Header (Data, Pos, Tag, Len);
      if Tag /= 16#30# then
         raise Encoding_Error with "Invalid RSA public key: expected SEQUENCE";
      end if;
      if Len = 0 or else Pos + Len - 1 /= Data'Last then
         raise Encoding_Error with "Trailing data after the RSA public key";
      end if;
      declare
         T1 : Byte;
         L1 : Ada.Streams.Stream_Element_Offset;
      begin
         DER.Get_Header (Data, Pos, T1, L1);
         if T1 = 16#30# then
            --  X.509 SubjectPublicKeyInfo: SEQUENCE { AlgorithmIdentifier, BIT STRING }
            declare
               Alg_End : constant Ada.Streams.Stream_Element_Offset := Pos + L1 - 1;
               T2      : Byte;
               L2      : Ada.Streams.Stream_Element_Offset;
            begin
               Check_RSA_OID (Data, Pos);
               Skip_Params (Data, Pos, Alg_End);
               DER.Get_Header (Data, Pos, T2, L2);  --  subjectPublicKey BIT STRING
               if T2 /= 16#03# or else L2 < 1 or else Data (Pos) /= 0 then
                  raise Encoding_Error with "Invalid SubjectPublicKeyInfo: bad BIT STRING";
               end if;
               return Parse_RSA_Public_Key (Data (Pos + 1 .. Pos + L2 - 1));
            end;
         else
            --  PKCS#1 RSAPublicKey
            return Parse_RSA_Public_Key (Data);
         end if;
      end;
   end Load_Public_Key;

   function Load_Private_Key (Data : in Ada.Streams.Stream_Element_Array) return Private_Key is
      Pos : Ada.Streams.Stream_Element_Offset := Data'First;
      Tag : Byte;
      Len : Ada.Streams.Stream_Element_Offset;
   begin
      DER.Get_Header (Data, Pos, Tag, Len);
      if Tag /= 16#30# then
         raise Encoding_Error with "Invalid RSA private key: expected SEQUENCE";
      end if;
      if Len = 0 or else Pos + Len - 1 /= Data'Last then
         raise Encoding_Error with "Trailing data after the RSA private key";
      end if;
      declare
         T1 : Byte;
         L1 : Ada.Streams.Stream_Element_Offset;
         P2 : Ada.Streams.Stream_Element_Offset;
         T2 : Byte;
         L2 : Ada.Streams.Stream_Element_Offset;
      begin
         DER.Get_Header (Data, Pos, T1, L1);  --  first element: version INTEGER
         if T1 = 16#02# then
            P2 := Pos + L1;  --  second element header position
            if P2 <= Data'Last then
               declare
                  Q : Ada.Streams.Stream_Element_Offset := P2;
               begin
                  DER.Get_Header (Data, Q, T2, L2);  --  peek at the second element
               end;
            else
               T2 := 0;
               L2 := 0;
            end if;
            if T2 = 16#30# then
               --  PKCS#8 PrivateKeyInfo: SEQUENCE { version, AlgorithmIdentifier, OCTET STRING }
               declare
                  P       : Ada.Streams.Stream_Element_Offset := P2;
                  A       : Byte;
                  B       : Ada.Streams.Stream_Element_Offset;
                  Alg_End : Ada.Streams.Stream_Element_Offset;
               begin
                  DER.Get_Header (Data, P, A, B);  --  AlgorithmIdentifier SEQUENCE
                  if A /= 16#30# then
                     raise Encoding_Error with "Invalid PKCS#8 AlgorithmIdentifier";
                  end if;
                  Alg_End := P + B - 1;
                  Check_RSA_OID (Data, P);
                  Skip_Params (Data, P, Alg_End);
                  DER.Get_Header (Data, P, A, B);  --  privateKey OCTET STRING
                  if A /= 16#04# then
                     raise Encoding_Error with "Invalid PKCS#8 key: expected OCTET STRING";
                  end if;
                  return Parse_RSA_Private_Key (Data (P .. P + B - 1));
               end;
            end if;
         end if;
         --  PKCS#1 RSAPrivateKey
         return Parse_RSA_Private_Key (Data);
      end;
   end Load_Private_Key;

   --  ====================== RSASSA-PKCS1-v1_5 (RFC 8017 section 8.2) ======================

   function Sign (Priv    : in Private_Key;
                  Message : in Ada.Streams.Stream_Element_Array;
                  Hash    : in Hash_Id := SHA_256)
                  return Ada.Streams.Stream_Element_Array is
      K   : constant Ada.Streams.Stream_Element_Offset := Key_Length (Priv);
      EM  : constant Ada.Streams.Stream_Element_Array (1 .. K)
        := EMSA_PKCS1 (Message, Hash, Natural (K));
      M   : constant Big := OS2IP (EM);
      S   : constant Big := Mod_Exp (M, Priv.D, Priv.N, Priv.Ctx);
      Sig : Ada.Streams.Stream_Element_Array (1 .. K);
   begin
      I2OSP (S, Sig);
      return Sig;
   end Sign;

   function Verify (Pub       : in Public_Key;
                    Message   : in Ada.Streams.Stream_Element_Array;
                    Signature : in Ada.Streams.Stream_Element_Array;
                    Hash      : in Hash_Id := SHA_256) return Boolean is
      K : constant Ada.Streams.Stream_Element_Offset := Key_Length (Pub);
   begin
      if Signature'Length /= K then
         return False;
      end if;
      declare
         S : constant Big := OS2IP (Signature);
      begin
         if Cmp (S, Pub.N) >= 0 then
            return False;
         end if;
         declare
            M  : constant Big := Mod_Exp (S, Pub.E, Pub.N, Pub.Ctx);
            EM : Ada.Streams.Stream_Element_Array (1 .. K);
         begin
            I2OSP (M, EM);
            return EM = EMSA_PKCS1 (Message, Hash, Natural (K));
         end;
      end;
   end Verify;

   --  ====================== RSAES-PKCS1-v1_5 (RFC 8017 section 7.2) ======================

   function Encrypt (Pub     : in Public_Key;
                     Gen     : in out Util.Encoders.Random.Generator'Class;
                     Message : in Ada.Streams.Stream_Element_Array)
                     return Ada.Streams.Stream_Element_Array is
      K      : constant Ada.Streams.Stream_Element_Offset := Key_Length (Pub);
      PS_Len : constant Natural := Natural (K) - Natural (Message'Length) - 3;
      EM     : Ada.Streams.Stream_Element_Array (1 .. K);
   begin
      if Natural (Message'Length) > Natural (K) - 11 then
         raise Encoding_Error with "Message too long for the RSA key";
      end if;
      EM (1) := 0;
      EM (2) := 2;
      declare
         PS : Ada.Streams.Stream_Element_Array
           (1 .. Ada.Streams.Stream_Element_Offset (PS_Len));
      begin
         Util.Encoders.Random.Generate_Nonzero (Gen, PS);
         for I in PS'Range loop
            EM (2 + I) := PS (I);
         end loop;
      end;
      EM (Ada.Streams.Stream_Element_Offset (3 + PS_Len)) := 0;
      for I in Message'Range loop
         EM (Ada.Streams.Stream_Element_Offset (4 + PS_Len + Natural (I - Message'First)))
           := Message (I);
      end loop;
      declare
         M   : constant Big := OS2IP (EM);
         C   : constant Big := Mod_Exp (M, Pub.E, Pub.N, Pub.Ctx);
         Cipher : Ada.Streams.Stream_Element_Array (1 .. K);
      begin
         I2OSP (C, Cipher);
         return Cipher;
      end;
   end Encrypt;

   function Decrypt (Priv    : in Private_Key;
                     Data    : in Ada.Streams.Stream_Element_Array;
                     Message : out Ada.Streams.Stream_Element_Array) return Boolean is
      K : constant Ada.Streams.Stream_Element_Offset := Key_Length (Priv);
   begin
      if Data'Length /= K then
         return False;
      end if;
      declare
         C : constant Big := OS2IP (Data);
      begin
         if Cmp (C, Priv.N) >= 0 then
            return False;
         end if;
         declare
            M  : constant Big := Mod_Exp (C, Priv.D, Priv.N, Priv.Ctx);
            EM : Ada.Streams.Stream_Element_Array (1 .. K);
            Sep : Natural := 0;
         begin
            I2OSP (M, EM);
            if EM (1) /= 0 or else EM (2) /= 2 then
               return False;
            end if;
            --  find the 0x00 separator after at least 8 non-zero padding bytes
            for I in 3 .. Natural (K) loop
               if EM (Ada.Streams.Stream_Element_Offset (I)) = 0 then
                  Sep := I;
                  exit;
               end if;
            end loop;
            if Sep < 11 then  --  at least 8 padding bytes: Sep - 3 >= 8
               return False;
            end if;
            Message := EM (Ada.Streams.Stream_Element_Offset (Sep + 1) .. K);
            return True;
         end;
      end;
   end Decrypt;

end Util.Encoders.RSA;
