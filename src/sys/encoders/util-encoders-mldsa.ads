-----------------------------------------------------------------------
--  util-encoders-mldsa -- ML-DSA digital signature (FIPS 204) in pure Ada
--  Copyright (C) 2026 Stephane Carrez
--  Written by Stephane Carrez (Stephane.Carrez@gmail.com)
--  SPDX-License-Identifier: Apache-2.0
-----------------------------------------------------------------------
with Ada.Streams;
with Util.Encoders.Random;

--  == ML-DSA digital signature ==
--  The `Util.Encoders.MLDSA` package implements the ML-DSA digital signature
--  algorithm defined by FIPS 204 (*Module-Lattice-Based Digital Signature
--  Standard*).  The implementation is written in pure Ada and does not
--  depend on any external cryptographic library: the SHAKE hash functions are
--  provided by the `Util.Encoders.SHA3` package and the arithmetic over the
--  ring `R_q = Z_q[X]/(X^256 + 1)` is provided by the `Util.Encoders.MLDSA.Ring`
--  child package.
--
--  ML-DSA is defined for three parameter sets: ML-DSA-44, ML-DSA-65 and
--  ML-DSA-87.  The size in bytes of the keys and signatures depends on the
--  parameter set:
--
--  | Parameter set | Public key | Private key | Signature |
--  |---------------|-----------:|------------:|----------:|
--  | ML-DSA-44     |       1312 |        2560 |      2420 |
--  | ML-DSA-65     |       1952 |        4032 |      3309 |
--  | ML-DSA-87     |       2592 |        4896 |      4627 |
--
--  Only the ML-DSA-44 parameter set is currently supported.
--
--  An ML-DSA private key is the bit-packed secret key (2560 bytes for
--  ML-DSA-44) held in a `Secret_Key` so that it is safely erased when the
--  object is destroyed.  The private key can be created from a random
--  generator or from a 32-byte seed:
--
--    Key : Util.Encoders.MLDSA.Private_Key;
--    ...
--       Util.Encoders.MLDSA.Create_Private_Key (Gen, Key);
--
--  And from the private key, we can obtain the public key:
--
--    Pub_Key : constant Util.Encoders.MLDSA.Public_Key
--       := Util.Encoders.MLDSA.Get_Public_Key (Key);
--
--  The signature is produced by the deterministic `Sign` function
--  (FIPS 204 with rnd = 0, so that signing the same message with the same
--  key produces the same signature):
--
--    S : constant Util.Encoders.MLDSA.Signature
--       := Util.Encoders.MLDSA.Sign (Key, Data);
--
--  And the verification is made by the `Verify` function with the public key:
--
--    Ok : constant Boolean
--       := Util.Encoders.MLDSA.Verify (Pub_Key, Data, S);
package Util.Encoders.MLDSA with Preelaborate => False is

   --  The ML-DSA parameter sets (FIPS 204, Table 2).
   type Parameter_Set is (ML_DSA_44, ML_DSA_65, ML_DSA_87);

   --  Return the size in bytes of a public key for the parameter set.
   function Public_Key_Size (Set : in Parameter_Set) return Positive;

   --  Return the size in bytes of a private (secret) key for the parameter set.
   function Private_Key_Size (Set : in Parameter_Set) return Positive;

   --  Return the size in bytes of a signature for the parameter set.
   function Signature_Size (Set : in Parameter_Set) return Positive;

   --  Size in bytes of the seed used to generate a private key.
   Seed_Size : constant := 32;

   --  Size in bytes of the ML-DSA-44 public key, private key and signature
   --  (FIPS 204, Table 2).
   ML_DSA_44_Public_Key_Size  : constant := 1312;
   ML_DSA_44_Private_Key_Size : constant := 2560;
   ML_DSA_44_Signature_Size   : constant := 2420;

   --  An ML-DSA-44 private key: the bit-packed secret key, safely erased.
   subtype Private_Key is Util.Encoders.Secret_Key (Length => ML_DSA_44_Private_Key_Size);

   --  An ML-DSA-44 public key.
   subtype Public_Key is Ada.Streams.Stream_Element_Array (1 .. ML_DSA_44_Public_Key_Size);

   --  An ML-DSA-44 signature.
   subtype Signature is Ada.Streams.Stream_Element_Array (1 .. ML_DSA_44_Signature_Size);

   --  Create a new random ML-DSA-44 private key using the given random
   --  generator (a random 32-byte seed is generated and expanded).
   procedure Create_Private_Key (Gen : in out Util.Encoders.Random.Generator'Class;
                                 Key : out Private_Key);

   --  Create an ML-DSA-44 private key from a 32-byte seed (FIPS 204, KeyGen).
   procedure Create_Private_Key (Seed : in Ada.Streams.Stream_Element_Array;
                                 Key  : out Private_Key)
     with Pre => Seed'Length = Seed_Size;

   --  Derive the public key associated with the private key (FIPS 204, KeyGen).
   function Get_Public_Key (Key : in Private_Key) return Public_Key;

   --  Sign the message with the ML-DSA-44 private key (FIPS 204, Sign with
   --  rnd = 0, i.e. the deterministic variant).  Returns the 2420-byte signature.
   function Sign (Key     : in Private_Key;
                  Message : in Ada.Streams.Stream_Element_Array) return Signature;

   --  Verify the ML-DSA-44 signature of the message with the public key
   --  (FIPS 204, Verify).  Returns True when the signature is valid for the
   --  message and the public key, False otherwise (including when the
   --  signature does not have the expected 2420-byte length).
   function Verify (Public    : in Public_Key;
                    Message   : in Ada.Streams.Stream_Element_Array;
                    Signature : in Ada.Streams.Stream_Element_Array) return Boolean;

end Util.Encoders.MLDSA;
