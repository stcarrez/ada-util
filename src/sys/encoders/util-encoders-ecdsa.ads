-----------------------------------------------------------------------
--  util-encoders-ecdsa -- ECDSA digital signature over NIST P-256 (pure Ada)
--  Copyright (C) 2026 Stephane Carrez
--  Written by Stephane Carrez (Stephane.Carrez@gmail.com)
--  SPDX-License-Identifier: Apache-2.0
-----------------------------------------------------------------------

with Ada.Streams;
with Util.Encoders.Random;

--  == ECDSA digital signature over the NIST P-256 curve ==
--  The `Util.Encoders.ECDSA` package implements the ECDSA digital signature
--  algorithm defined by FIPS 186-5 / SEC 1 over the NIST P-256 curve
--  (secp256r1, prime256v1).  The curve arithmetic is provided by the
--  `Util.Encoders.P256` package, the SHA-256 hash function by the
--  `Util.Encoders.SHA256` package and the deterministic nonce of RFC 6979
--  uses HMAC-SHA-256 (`Util.Encoders.HMAC.SHA256`).  The implementation is
--  written in pure Ada and does not depend on any external cryptographic
--  library.
--
--  An ECDSA private key is a 32-byte scalar `d` in the range [1, n-1] where
--  `n` is the order of the P-256 base point.  The public key is the 65-byte
--  uncompressed encoding of the curve point `[d]G` (`0x04 || X || Y`).
--  A signature is the DER encoding of the `SEQUENCE { r, s }` integers
--  (the format produced by `openssl dgst -sha256 -sign`); the raw
--  64-byte `r || s` form is also accepted by `Verify`.
--
--  The creation of a private key can be made by using a secure random
--  generator (See `Util.Encoders.Random.Secure`):
--
--    Key : Util.Encoders.ECDSA.Private_Key;
--    ...
--       Util.Encoders.ECDSA.Create_Private_Key (Gen, Key);
--
--  And from the private key, we can obtain the public key:
--
--    Pub_Key : Util.Encoders.ECDSA.Public_Key
--       := Util.Encoders.ECDSA.Get_Public_Key (Key);
--
--  The signature is produced by the `Sign` function with the private key
--  (the nonce is deterministic as specified by RFC 6979):
--
--    S : constant Ada.Streams.Stream_Element_Array
--      := Util.Encoders.ECDSA.Sign (Key, Content);
--
--  And the verification is made by the `Verify` function with the public key:
--
--    Ok : constant Boolean := Util.Encoders.ECDSA.Verify (Pub_Key, Content, S);
--
--  Keys can also be loaded from their DER encoded representation (the
--  base64-decoded content of a PEM block) with the `Load_Private_Key` and
--  `Load_Public_Key` functions; the raw 32-byte scalar and the raw point
--  encoding are also accepted.  This allows keys produced by
--  `openssl genpkey -algorithm EC -pkeyopt ec_paramgen_curve:P-256`
--  (PKCS#8 *PRIVATE KEY*, SEC1 *EC PRIVATE KEY* and X.509
--  *PUBLIC KEY*) to be used directly.
package Util.Encoders.ECDSA is

   --  Number of bytes of a P-256 private key (the scalar d) or of the
   --  coordinates of a signature component (r or s).
   Key_Size : constant := 32;

   --  An ECDSA private key: a 32-byte scalar.  The key is limited: it cannot
   --  be copied and its content is cleared when the object is destroyed.
   subtype Private_Key is Util.Encoders.Secret_Key (Length => Key_Size);

   --  An ECDSA public key: the 65-byte uncompressed encoding of the point
   --  (0x04 || X || Y).
   subtype Public_Key is Ada.Streams.Stream_Element_Array (1 .. 65);

   --  Create a new random ECDSA private key using the given random generator.
   --  A random 32-byte scalar is drawn until it falls in the valid range
   --  [1, n-1].
   procedure Create_Private_Key (Gen : in out Util.Encoders.Random.Generator'Class;
                                 Key : out Private_Key);

   --  Derive the public key associated with the private key: the 65-byte
   --  encoding of the point [d]G.
   function Get_Public_Key (Key : in Private_Key) return Public_Key;

   --  Sign the message with the ECDSA private key over P-256 with SHA-256
   --  (FIPS 186-5).  The nonce k is deterministic as specified by RFC 6979.
   --  Returns the DER encoding of the signature SEQUENCE { r, s }.
   function Sign (Priv    : in Private_Key;
                  Message : in Ada.Streams.Stream_Element_Array)
                  return Ada.Streams.Stream_Element_Array;

   --  Verify the ECDSA signature of the message with the public key.
   --  The signature can be the DER encoding of SEQUENCE { r, s } or the
   --  raw 64-byte r || s form.  Returns True when the signature is valid
   --  for the message and the public key, False otherwise.
   function Verify (Pub       : in Public_Key;
                    Message   : in Ada.Streams.Stream_Element_Array;
                    Signature : in Ada.Streams.Stream_Element_Array) return Boolean;

   --  Load an ECDSA private key from its DER encoded representation:
   --  either the raw 32-byte scalar, a PKCS#8 **PrivateKeyInfo** with the
   --  id-ecPublicKey / prime256v1 algorithms (PEM *PRIVATE KEY*), or a
   --  SEC1 **ECPrivateKey** (PEM *EC PRIVATE KEY*).
   --  Raises **Encoding_Error** if the data is not a valid P-256 private key.
   function Load_Private_Key (Data : in Ada.Streams.Stream_Element_Array) return Private_Key;

   --  Load an ECDSA public key from its DER encoded representation: either
   --  the raw point encoding (33-byte compressed or 65-byte uncompressed),
   --  or an X.509 **SubjectPublicKeyInfo** with the id-ecPublicKey /
   --  prime256v1 algorithms (PEM *PUBLIC KEY*).  The returned key is
   --  always the 65-byte uncompressed encoding.
   --  Raises **Encoding_Error** if the data is not a valid P-256 public key.
   function Load_Public_Key (Data : in Ada.Streams.Stream_Element_Array) return Public_Key;

end Util.Encoders.ECDSA;
