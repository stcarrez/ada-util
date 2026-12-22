-----------------------------------------------------------------------
--  util-encoders-ecdsa -- ECDSA digital signature over NIST P-256 (pure Ada)
--  Copyright (C) 2026 Stephane Carrez
--  Written by Stephane Carrez (Stephane.Carrez@gmail.com)
--  SPDX-License-Identifier: Apache-2.0
-----------------------------------------------------------------------

with Util.Encoders.DER;
with Util.Encoders.Limbs;
with Util.Encoders.HMAC.SHA256;
with Util.Encoders.P256;
with Util.Encoders.SHA256;

package body Util.Encoders.ECDSA is

   use type Util.Encoders.Limbs.Limbs8;

   subtype Byte is Ada.Streams.Stream_Element;

   use Util.Encoders.P256;

   --  DER OID 1.2.840.10045.2.1 (id-ecPublicKey).
   EC_PubKey_OID : constant Ada.Streams.Stream_Element_Array
     := [16#2A#, 16#86#, 16#48#, 16#CE#, 16#3D#, 16#02#, 16#01#];

   --  DER OID 1.2.840.10045.3.1.7 (prime256v1 / secp256r1).
   P256_OID : constant Ada.Streams.Stream_Element_Array
     := [16#2A#, 16#86#, 16#48#, 16#CE#, 16#3D#, 16#03#, 16#01#, 16#07#];

   --  Return the affine X coordinate of P reduced modulo n.
   function Affine_X_Mod_N (P : in Point) return Limbs8;

   --  Convert a DER INTEGER content (big-endian, possibly with a leading 0x00)
   --  into a scalar.  Ok is False when the value does not fit in 32 bytes.
   function Int_To_Scalar (Content : in Ada.Streams.Stream_Element_Array;
                          Ok      : out Boolean) return Limbs8;

   procedure Check_EC_Alg (Data    : in Ada.Streams.Stream_Element_Array;
                         Pos     : in out Ada.Streams.Stream_Element_Offset;
                         Alg_End : in Ada.Streams.Stream_Element_Offset);
   procedure Get_Scalar_Octet (Buf : in Ada.Streams.Stream_Element_Array;
                               Pos : in out Ada.Streams.Stream_Element_Offset;
                               D   : out Ada.Streams.Stream_Element_Array);
   function Parse_Signature (Sig : in Ada.Streams.Stream_Element_Array;
                             R, S : out Limbs8) return Boolean;

   --  Parse the DER SEQUENCE { INTEGER r, INTEGER s } signature.
   function Parse_DER_Sig (Sig : in Ada.Streams.Stream_Element_Array;
                          R, S : out Limbs8) return Boolean;

   --  Return the affine X coordinate of a Jacobian point (assumes Z /= 0).
   function Affine_X (P : in Point) return Fe;

   --  Compute the SHA-256 hash of the message.
   function Hash_Message (Message : in Ada.Streams.Stream_Element_Array)
                          return Util.Encoders.SHA256.Hash_Array;

   --  Compute the HMAC-SHA-256 of Data with the key K.
   function Hmac (K, Data : in Ada.Streams.Stream_Element_Array)
                  return Util.Encoders.SHA256.Hash_Array;

   --  Compute the HMAC-SHA-256 of Data with the key K.
   function Hmac (K, Data : in Ada.Streams.Stream_Element_Array)
                  return Util.Encoders.SHA256.Hash_Array is
      R : Util.Encoders.SHA256.Hash_Array;
   begin
      Util.Encoders.HMAC.SHA256.Sign (K, Data, R);
      return R;
   end Hmac;

   --  Compute the SHA-256 hash of the message.
   function Hash_Message (Message : in Ada.Streams.Stream_Element_Array)
                          return Util.Encoders.SHA256.Hash_Array is
      Ctx : Util.Encoders.SHA256.Context;
      H   : Util.Encoders.SHA256.Hash_Array;
   begin
      Util.Encoders.SHA256.Update (Ctx, Message);
      Util.Encoders.SHA256.Finish (Ctx, H);
      return H;
   end Hash_Message;

   --  Return the affine X coordinate of a Jacobian point (assumes Z /= 0).
   function Affine_X (P : in Point) return Fe is
      ZI : constant Fe := Fe_Inv (P.Z);
   begin
      return Fe_Mul (P.X, Fe_Mul (ZI, ZI));
   end Affine_X;

   --  Return the affine X coordinate of P reduced modulo n.
   function Affine_X_Mod_N (P : in Point) return Limbs8 is
      B : Ada.Streams.Stream_Element_Array (1 .. 32);
   begin
      Fe_To_Bytes (Affine_X (P), B);
      return Sc_Reduce (Limbs8_From_Bytes (B));
   end Affine_X_Mod_N;

   procedure Create_Private_Key (Gen : in out Util.Encoders.Random.Generator'Class;
                                 Key : out Private_Key) is
   begin
      loop
         Util.Encoders.Random.Generate (Gen, Key.Secret);
         if Sc_Is_Valid (Limbs8_From_Bytes (Key.Secret)) then
            return;
         end if;
      end loop;
   end Create_Private_Key;

   function Get_Public_Key (Key : in Private_Key) return Public_Key is
      D : constant Limbs8 := Limbs8_From_Bytes (Key.Secret);
   begin
      return Point_Encode (Scalar_Mult (D, Base_Point));
   end Get_Public_Key;

   function Sign (Priv    : in Private_Key;
                  Message : in Ada.Streams.Stream_Element_Array)
                  return Ada.Streams.Stream_Element_Array is
      H  : constant Util.Encoders.SHA256.Hash_Array := Hash_Message (Message);
      Z  : constant Limbs8 := Sc_Reduce (Limbs8_From_Bytes (H));
      D  : constant Limbs8 := Limbs8_From_Bytes (Priv.Secret);
      Zb : Ada.Streams.Stream_Element_Array (1 .. 32);
      V  : Util.Encoders.SHA256.Hash_Array := [others => 16#01#];
      K  : Util.Encoders.SHA256.Hash_Array := [others => 0];
      K_Sc, R_Sc, S_Sc : Limbs8;
      R_Pt : Point;
      Rb, Sb : Ada.Streams.Stream_Element_Array (1 .. 32);
   begin
      --  RFC 6979 deterministic nonce with HMAC-SHA-256 (qlen = 256 = hlen).
      Limbs8_To_Bytes (Z, Zb);
      K := Hmac (K, V & [16#00#] & Priv.Secret & Zb);
      V := Hmac (K, V);
      K := Hmac (K, V & [16#01#] & Priv.Secret & Zb);
      V := Hmac (K, V);
      loop
         V := Hmac (K, V);
         K_Sc := Limbs8_From_Bytes (V);
         if Sc_Is_Valid (K_Sc) then
            R_Pt := Scalar_Mult (K_Sc, Base_Point);
            if not Point_Is_Infinity (R_Pt) then
               R_Sc := Affine_X_Mod_N (R_Pt);
               if not Sc_Is_Zero (R_Sc) then
                  S_Sc := Sc_Mul (Sc_Inv (K_Sc), Sc_Add (Z, Sc_Mul (R_Sc, D)));
                  if not Sc_Is_Zero (S_Sc) then
                     Limbs8_To_Bytes (R_Sc, Rb);
                     Limbs8_To_Bytes (S_Sc, Sb);
                     return Util.Encoders.DER.Encode_Sequence
                       (Util.Encoders.DER.Encode_Integer (Rb)
                        & Util.Encoders.DER.Encode_Integer (Sb));
                  end if;
               end if;
            end if;
         end if;
         K := Hmac (K, V & [16#00#]);
         V := Hmac (K, V);
      end loop;
   end Sign;

   --  Convert a DER INTEGER content (big-endian, possibly with a leading 0x00)
   --  into a scalar.  Ok is False when the value does not fit in 32 bytes.
   function Int_To_Scalar (Content : in Ada.Streams.Stream_Element_Array;
                          Ok      : out Boolean) return Limbs8 is
      First : Ada.Streams.Stream_Element_Offset := Content'First;
      B     : Ada.Streams.Stream_Element_Array (1 .. 32) := [others => 0];
   begin
      while First <= Content'Last and then Content (First) = 0 loop
         First := First + 1;
      end loop;
      Ok := Content'Last - First + 1 in 1 .. 32;
      if Ok then
         B (33 - (Content'Last - First + 1) .. 32) := Content (First .. Content'Last);
      end if;
      return Limbs8_From_Bytes (B);
   end Int_To_Scalar;

   --  Parse the DER SEQUENCE { INTEGER r, INTEGER s } signature.
   function Parse_DER_Sig (Sig : in Ada.Streams.Stream_Element_Array;
                          R, S : out Limbs8) return Boolean is
      Pos : Ada.Streams.Stream_Element_Offset := Sig'First;
      Tag : Byte;
      Len : Ada.Streams.Stream_Element_Offset;
      Ok  : Boolean;
   begin
      Util.Encoders.DER.Get_Header (Sig, Pos, Tag, Len);
      if Tag /= Util.Encoders.DER.TAG_SEQUENCE
        or else Pos + Len - 1 /= Sig'Last
      then
         return False;
      end if;
      declare
         Rb : constant Ada.Streams.Stream_Element_Array
           := Util.Encoders.DER.Get_Integer (Sig, Pos);
         Sb : constant Ada.Streams.Stream_Element_Array
           := Util.Encoders.DER.Get_Integer (Sig, Pos);
      begin
         R := Sc_Reduce (Int_To_Scalar (Rb, Ok));
         if not Ok then
            return False;
         end if;
         S := Sc_Reduce (Int_To_Scalar (Sb, Ok));
         return Ok;
      end;
   exception
      when Encoding_Error =>
         return False;
   end Parse_DER_Sig;

   --  Parse the signature and return the r and s scalars in [1, n-1].
   function Parse_Signature (Sig : in Ada.Streams.Stream_Element_Array;
                            R, S : out Limbs8) return Boolean is
   begin
      R := [others => 0];
      S := [others => 0];
      if Sig'Length = 2 * Key_Size then
         --  Raw 64-byte r || s form.
         R := Sc_Reduce (Limbs8_From_Bytes (Sig (Sig'First .. Sig'First + 31)));
         S := Sc_Reduce (Limbs8_From_Bytes (Sig (Sig'First + 32 .. Sig'Last)));
      elsif not Parse_DER_Sig (Sig, R, S) then
         return False;
      end if;
      return Sc_Is_Valid (R) and then Sc_Is_Valid (S);
   end Parse_Signature;

   function Verify (Pub       : in Public_Key;
                    Message   : in Ada.Streams.Stream_Element_Array;
                    Signature : in Ada.Streams.Stream_Element_Array) return Boolean is
      R_Sc, S_Sc : Limbs8;
      H  : constant Util.Encoders.SHA256.Hash_Array := Hash_Message (Message);
      Z  : constant Limbs8 := Sc_Reduce (Limbs8_From_Bytes (H));
      Q  : Point;
      W, U1, U2 : Limbs8;
      P  : Point;
   begin
      if not Parse_Signature (Signature, R_Sc, S_Sc) then
         return False;
      end if;
      begin
         Q := Point_Decode (Pub);
      exception
         when Encoding_Error =>
            return False;
      end;
      W  := Sc_Inv (S_Sc);
      U1 := Sc_Mul (Z, W);
      U2 := Sc_Mul (R_Sc, W);
      P  := Point_Add (Scalar_Mult (U1, Base_Point), Scalar_Mult (U2, Q));
      if Point_Is_Infinity (P) then
         return False;
      end if;
      return Affine_X_Mod_N (P) = R_Sc;
   end Verify;

   --  Read the 32-byte private key scalar OCTET STRING at Pos.
   procedure Get_Scalar_Octet (Buf : in Ada.Streams.Stream_Element_Array;
                               Pos : in out Ada.Streams.Stream_Element_Offset;
                               D   : out Ada.Streams.Stream_Element_Array) is
      Tag : Byte;
      Len : Ada.Streams.Stream_Element_Offset;
   begin
      Util.Encoders.DER.Get_Header (Buf, Pos, Tag, Len);
      if Tag /= Util.Encoders.DER.TAG_OCTET_STRING or else Len /= Key_Size then
         raise Encoding_Error with "Invalid EC private key: expected 32-byte OCTET STRING";
      end if;
      D := Buf (Pos .. Pos + Len - 1);
      Pos := Pos + Len;
   end Get_Scalar_Octet;

   --  Check the AlgorithmIdentifier at Pos: id-ecPublicKey with prime256v1
   --  parameters.  Pos must be moved past the AlgorithmIdentifier SEQUENCE.
   procedure Check_EC_Alg (Data    : in Ada.Streams.Stream_Element_Array;
                         Pos     : in out Ada.Streams.Stream_Element_Offset;
                         Alg_End : in Ada.Streams.Stream_Element_Offset) is
   begin
      if Util.Encoders.DER.Get_OID (Data, Pos) /= EC_PubKey_OID then
         raise Encoding_Error with "Not an EC public key (unsupported algorithm OID)";
      end if;
      if Pos <= Alg_End then
         --  The curve parameters must be present for an EC key.
         if Util.Encoders.DER.Get_OID (Data, Pos) /= P256_OID then
            raise Encoding_Error with "Not a P-256 key (unsupported curve OID)";
         end if;
      end if;
      if Pos - 1 /= Alg_End then
         raise Encoding_Error with "Invalid EC AlgorithmIdentifier";
      end if;
   end Check_EC_Alg;

   function Load_Private_Key (Data : in Ada.Streams.Stream_Element_Array) return Private_Key is
      Pos : Ada.Streams.Stream_Element_Offset := Data'First;
      Tag : Byte;
      Len : Ada.Streams.Stream_Element_Offset;
      D   : Ada.Streams.Stream_Element_Array (1 .. Key_Size);
   begin
      if Data'Length = Key_Size then
         --  Raw 32-byte scalar.
         if not Sc_Is_Valid (Limbs8_From_Bytes (Data)) then
            raise Encoding_Error with "Invalid ECDSA private key: scalar out of range";
         end if;
         return Key : Private_Key do
            Key.Secret := Data;
         end return;
      end if;
      Util.Encoders.DER.Get_Header (Data, Pos, Tag, Len);
      if Tag /= Util.Encoders.DER.TAG_SEQUENCE
        or else Len = 0 or else Pos + Len - 1 /= Data'Last
      then
         raise Encoding_Error with "Invalid ECDSA private key: expected SEQUENCE";
      end if;
      declare
         Ver : constant Ada.Streams.Stream_Element_Array
           := Util.Encoders.DER.Get_Integer (Data, Pos);
      begin
         if Ver = [16#00#] then
            --  PKCS#8 PrivateKeyInfo: AlgorithmIdentifier + OCTET STRING (SEC1).
            Util.Encoders.DER.Get_Header (Data, Pos, Tag, Len);
            if Tag /= Util.Encoders.DER.TAG_SEQUENCE then
               raise Encoding_Error with "Invalid PKCS#8 AlgorithmIdentifier";
            end if;
            declare
               Alg_End : constant Ada.Streams.Stream_Element_Offset := Pos + Len - 1;
            begin
               Check_EC_Alg (Data, Pos, Alg_End);
            end;
            Util.Encoders.DER.Get_Header (Data, Pos, Tag, Len);
            if Tag /= Util.Encoders.DER.TAG_OCTET_STRING then
               raise Encoding_Error with "Invalid PKCS#8 key: expected OCTET STRING";
            end if;
            declare
               Sec1 : constant Ada.Streams.Stream_Element_Array
                 := Util.Encoders.DER.Get_Content (Data, Pos, Len);
               P2   : Ada.Streams.Stream_Element_Offset := Sec1'First;
               T2   : Byte;
               L2   : Ada.Streams.Stream_Element_Offset;
            begin
               Pos := Pos + Len;
               if Pos - 1 /= Data'Last then
                  raise Encoding_Error with "Trailing data after the ECDSA private key";
               end if;
               --  The OCTET STRING holds a SEC1 ECPrivateKey: SEQUENCE { INTEGER 1, ... }
               Util.Encoders.DER.Get_Header (Sec1, P2, T2, L2);
               if T2 /= Util.Encoders.DER.TAG_SEQUENCE then
                  raise Encoding_Error with "Invalid EC private key: expected SEQUENCE";
               end if;
               if Util.Encoders.DER.Get_Integer (Sec1, P2) /= [16#01#] then
                  raise Encoding_Error with "Unsupported EC private key version";
               end if;
               Get_Scalar_Octet (Sec1, P2, D);
            end;
         elsif Ver = [16#01#] then
            --  SEC1 ECPrivateKey directly.
            Get_Scalar_Octet (Data, Pos, D);
         else
            raise Encoding_Error with "Unsupported EC private key version";
         end if;
      end;
      if not Sc_Is_Valid (Limbs8_From_Bytes (D)) then
         raise Encoding_Error with "Invalid ECDSA private key: scalar out of range";
      end if;
      return Key : Private_Key do
         Key.Secret := D;
      end return;
   end Load_Private_Key;

   function Load_Public_Key (Data : in Ada.Streams.Stream_Element_Array) return Public_Key is
      Pos : Ada.Streams.Stream_Element_Offset := Data'First;
      Tag : Byte;
      Len : Ada.Streams.Stream_Element_Offset;
   begin
      if Data'Length in 33 | 65 then
         --  Raw point encoding; validate and normalize to the uncompressed form.
         return Point_Encode (Point_Decode (Data));
      end if;
      --  X.509 SubjectPublicKeyInfo: SEQUENCE { AlgorithmIdentifier, BIT STRING }
      Util.Encoders.DER.Get_Header (Data, Pos, Tag, Len);
      if Tag /= Util.Encoders.DER.TAG_SEQUENCE
        or else Len = 0 or else Pos + Len - 1 /= Data'Last
      then
         raise Encoding_Error with "Invalid ECDSA public key: expected SEQUENCE";
      end if;
      Util.Encoders.DER.Get_Header (Data, Pos, Tag, Len);
      if Tag /= Util.Encoders.DER.TAG_SEQUENCE then
         raise Encoding_Error with "Invalid SubjectPublicKeyInfo AlgorithmIdentifier";
      end if;
      declare
         Alg_End : constant Ada.Streams.Stream_Element_Offset := Pos + Len - 1;
      begin
         Check_EC_Alg (Data, Pos, Alg_End);
      end;
      Util.Encoders.DER.Get_Header (Data, Pos, Tag, Len);
      if Tag /= Util.Encoders.DER.TAG_BIT_STRING
        or else Len < 1 or else Data (Pos) /= 0
      then
         raise Encoding_Error with "Invalid SubjectPublicKeyInfo: bad BIT STRING";
      end if;
      declare
         Pt : constant Ada.Streams.Stream_Element_Array
           := Data (Pos + 1 .. Pos + Len - 1);
      begin
         Pos := Pos + Len;
         if Pos - 1 /= Data'Last then
            raise Encoding_Error with "Trailing data after the ECDSA public key";
         end if;
         return Point_Encode (Point_Decode (Pt));
      end;
   end Load_Public_Key;

end Util.Encoders.ECDSA;
