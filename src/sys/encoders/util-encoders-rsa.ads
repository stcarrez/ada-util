-----------------------------------------------------------------------
--  util-encoders-rsa -- RSA signing and encryption (RFC 8017) in pure Ada
--  Copyright (C) 2026 Stephane Carrez
--  Written by Stephane Carrez (Stephane.Carrez@gmail.com)
--  SPDX-License-Identifier: Apache-2.0
-----------------------------------------------------------------------


with Ada.Streams;
with Interfaces;
with Util.Encoders.Random;
private with Ada.Finalization;

--  == RSA digital signature and encryption ==
--  The `Util.Encoders.RSA` package implements the RSA algorithm defined by
--  RFC 8017 (*PKCS #1: RSA Cryptography Specifications*) in pure Ada, without
--  any external cryptographic library:
--
--  * `Sign/Verify` implement RSASSA-PKCS1-v1_5 (RFC 8017, section 8.2)
--    with SHA-256 or SHA-512 (the hash function is provided by the
--    `Util.Encoders.SHA256` and `Util.Encoders.SHA512` packages),
--  * `Encrypt/Decrypt` implement RSAES-PKCS1-v1_5 (RFC 8017, section 7.2).
--
--  An RSA public key is the pair (N, E) and a private key is the pair (N, D) where
--  N is the modulus.  Keys are loaded from big-endian byte arrays with
--  `Load_Public_Key` and `Load_Private_Key` (for example after decoding
--  a hexadecimal or base64 representation with `Util.Encoders.Base16` or
--  `Util.Encoders.Base64`).  Signatures and encrypted outputs have the same
--  length as the modulus.
--
--  Keys can also be loaded directly from their DER encoded representation with the
--  `Load_Public_Key` and `Load_Private_Key` overloads that take a single byte array:
--  the base64-decoded content of a PEM block.  Both the PKCS#1 (*RSA PUBLIC KEY* /
--  *RSA PRIVATE KEY*, RFC 8017 appendix A) and the wrapped PKCS#8 / X.509
--  SubjectPublicKeyInfo (*PUBLIC KEY* / *PRIVATE KEY*) forms with the
--  rsaEncryption algorithm are recognized.  A private key is a limited type: it
--  cannot be copied and its content is cleared when the object is destroyed.
--
--  A simple example to load a private key from its DER representation (the
--  base64-decoded content of a PEM *PRIVATE KEY* block), sign some content
--  and verify the signature with the public key loaded from its DER
--  representation (the PEM *PUBLIC KEY* block):
--
--    Priv : constant Util.Encoders.RSA.Private_Key
--      := Util.Encoders.RSA.Load_Private_Key (Der_Private_Key);
--    Pub  : constant Util.Encoders.RSA.Public_Key
--      := Util.Encoders.RSA.Load_Public_Key (Der_Public_Key);
--    S    : constant Ada.Streams.Stream_Element_Array
--      := Util.Encoders.RSA.Sign (Priv, Content);
--    Ok   : constant Boolean
--      := Util.Encoders.RSA.Verify (Pub, Content, S);
--
--  The biggest supported modulus is 4096-bit (512 bytes).
package Util.Encoders.RSA is

   --  Maximum size in bytes of the RSA modulus (4096 bits).
   Max_Modulus_Size : constant := 512;

   --  The hash function used by the RSASSA-PKCS1-v1_5 signature.
   type Hash_Id is (SHA_256, SHA_512);

   --  An RSA public key: the modulus N and the public exponent E.
   type Public_Key is private;

   --  An RSA private key: the modulus N and the private exponent D.
   --  The key is limited: it cannot be copied and its content is cleared
   --  when the object is destroyed.
   type Private_Key is tagged limited private;

   --  Load a public key from the modulus **N** and the public exponent **E**
   --  given as big-endian byte arrays.
   --  Raises **Encoding_Error** if the modulus is empty, too large or even.
   function Load_Public_Key (N : in Ada.Streams.Stream_Element_Array;
                             E : in Ada.Streams.Stream_Element_Array) return Public_Key;

   --  Load a private key from the modulus **N** and the private exponent **D**
   --  given as big-endian byte arrays.
   --  Raises **Encoding_Error** if the modulus is empty, too large or even.
   function Load_Private_Key (N : in Ada.Streams.Stream_Element_Array;
                              D : in Ada.Streams.Stream_Element_Array) return Private_Key;

   --  Load a public key from its DER encoded representation: either a PKCS#1
   --  **RSAPublicKey** (RFC 8017 appendix A.1.1) or an X.509
   --  **SubjectPublicKeyInfo** with the rsaEncryption algorithm.  This is
   --  typically the base64-decoded content of a PEM *PUBLIC KEY* or
   --  *RSA PUBLIC KEY* block.
   --  Raises **Encoding_Error** if the data is not a valid RSA public key.
   function Load_Public_Key (Data : in Ada.Streams.Stream_Element_Array) return Public_Key;

   --  Load a private key from its DER encoded representation: either a PKCS#1
   --  **RSAPrivateKey** (RFC 8017 appendix A.1.2) or a PKCS#8
   --  **PrivateKeyInfo** with the rsaEncryption algorithm.  This is
   --  typically the base64-decoded content of a PEM *PRIVATE KEY* or
   --  *RSA PRIVATE KEY* block.
   --  Raises **Encoding_Error** if the data is not a valid RSA private key.
   function Load_Private_Key (Data : in Ada.Streams.Stream_Element_Array) return Private_Key;

   --  Return the size in bytes of the RSA modulus, which is also the length
   --  of the signatures and of the encrypted outputs.
   function Key_Length (Key : in Public_Key) return Ada.Streams.Stream_Element_Offset;
   function Key_Length (Key : in Private_Key) return Ada.Streams.Stream_Element_Offset;

   --  Sign the message with the RSA private key using RSASSA-PKCS1-v1_5
   --  (RFC 8017, section 8.2) and the given hash function.
   --  Returns the signature, an array of **Key_Length** bytes.
   function Sign (Priv    : in Private_Key;
                  Message : in Ada.Streams.Stream_Element_Array;
                  Hash    : in Hash_Id := SHA_256)
                  return Ada.Streams.Stream_Element_Array;

   --  Verify the RSASSA-PKCS1-v1_5 signature of the message with the public key
   --  (RFC 8017, section 8.2.2).  Returns True when the signature is valid for
   --  the message and the public key, False otherwise (including when the
   --  signature does not have the expected modulus length).
   function Verify (Pub       : in Public_Key;
                    Message   : in Ada.Streams.Stream_Element_Array;
                    Signature : in Ada.Streams.Stream_Element_Array;
                    Hash      : in Hash_Id := SHA_256) return Boolean;

   --  Encrypt the message for the peer with the RSA public key using
   --  RSAES-PKCS1-v1_5 (RFC 8017, section 7.2).  The padding is generated with
   --  random bytes.  Returns the encrypted output, an array of
   --  **Key_Length** bytes.
   --  Raises **Encoding_Error** when the message is too large for the key.
   function Encrypt (Pub     : in Public_Key;
                     Gen     : in out Util.Encoders.Random.Generator'Class;
                     Message : in Ada.Streams.Stream_Element_Array)
                     return Ada.Streams.Stream_Element_Array;

   --  Decrypt the output produced by **Encrypt** with the RSA private key
   --  using RSAES-PKCS1-v1_5 (RFC 8017, section 7.2.2).  Returns True and the
   --  decrypted message in **Message** when the padding is valid, False
   --  otherwise (invalid padding, malformed data or wrong key length).
   function Decrypt (Priv    : in Private_Key;
                     Data    : in Ada.Streams.Stream_Element_Array;
                     Message : out Ada.Streams.Stream_Element_Array) return Boolean;

private

   --  A big unsigned integer held as little-endian 32-bit limbs.
   Max_Limbs : constant := (Max_Modulus_Size * 8 + 31) / 32;

   subtype Limb is Interfaces.Unsigned_32;
   type Limb_Array is array (0 .. Max_Limbs) of Limb;
   type Wide_Limb_Array is array (0 .. 2 * Max_Limbs + 1) of Limb;

   type Big is record
      L   : Limb_Array := [others => 0];
      Len : Natural := 0;
   end record;

   type Wide is record
      L   : Wide_Limb_Array := [others => 0];
      Len : Natural := 0;
   end record;

   --  Montgomery multiplication context for a modulus.
   type Mont_Ctx is record
      NPrime : Limb := 0;  --  -N^-1 mod 2^32
      R2     : Big;        --  R^2 mod N with R = 2^(32 * number of limbs of N)
   end record;

   type Public_Key is record
      N   : Big;
      E   : Big;
      Ctx : Mont_Ctx;
   end record;

   type Private_Key is limited new Ada.Finalization.Limited_Controlled with record
      N   : Big;
      D   : Big;
      Ctx : Mont_Ctx;
   end record;

   overriding
   procedure Finalize (Object : in out Private_Key);

end Util.Encoders.RSA;
