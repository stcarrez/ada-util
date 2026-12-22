-----------------------------------------------------------------------
--  util-encoders-mlkem -- ML-KEM key encapsulation mechanism (FIPS 203)
--  Copyright (C) 2026 Stephane Carrez
--  Written by Stephane Carrez (Stephane.Carrez@gmail.com)
--  SPDX-License-Identifier: Apache-2.0
-----------------------------------------------------------------------

with Ada.Streams;
with Util.Encoders.Random;

--  == ML-KEM key encapsulation ==
--  The `Util.Encoders.MLKEM` package implements the ML-KEM key encapsulation
--  mechanism defined by FIPS 203 (*Module-Lattice-Based Key-Encapsulation
--  Mechanism Standard*) in pure Ada, without any external cryptographic
--  library: the polynomial ring arithmetic over Z_3329[X]/(X^256+1) with
--  the NTT is provided by the child package `Util.Encoders.MLKEM.Ring` and
--  the SHA3/SHAKE hash functions by the `Util.Encoders.SHA3` package.
--
--  The package implements the ML-KEM-768 parameter set (FIPS 203, Table 1,
--  NIST security level 3): a public key is 1184 bytes, a private key is
--  2400 bytes, a ciphertext is 1088 bytes and the shared secret is 32 bytes.
--
--  A new key pair is created from a secure random generator (the 32-byte
--  seed `d` and the 32-byte value `z` are drawn from it, see FIPS 203 KeyGen):
--
--    Key : Util.Encoders.MLKEM.Private_Key;
--    ...
--       Util.Encoders.MLKEM.Create_Private_Key (Gen, Key);
--
--  And from the private key, we can obtain the public key:
--
--    Pub_Key : constant Util.Encoders.MLKEM.Public_Key
--      := Util.Encoders.MLKEM.Get_Public_Key (Key);
--
--  Encapsulation generates a random 32-byte message, encrypts it under the
--  public key and returns the shared secret together with the ciphertext:
--
--    K : Util.Encoders.MLKEM.Shared_Secret;
--    C : Util.Encoders.MLKEM.Ciphertext;
--    ...
--       Util.Encoders.MLKEM.Encaps (Pub_Key, Gen, K, C);
--
--  Decapsulation recomputes the shared secret from the private key and the
--  ciphertext (FIPS 203 Decaps, with implicit rejection):
--
--    K : constant Util.Encoders.MLKEM.Shared_Secret
--      := Util.Encoders.MLKEM.Decaps (Key, C);
--
--  The private key is a limited type: it cannot be copied and its content is
--  cleared when the object is destroyed.
package Util.Encoders.MLKEM with Preelaborate => False is

   --  The ML-KEM parameter sets (FIPS 203, Table 1).
   type Parameter_Set is (ML_KEM_512, ML_KEM_768, ML_KEM_1024);

   --  Return the size in bytes of a public key for the parameter set
   --  (384*k + 32).
   function Public_Key_Size (Set : in Parameter_Set) return Positive;

   --  Return the size in bytes of a private (decapsulation) key for the
   --  parameter set (768*k + 96).
   function Private_Key_Size (Set : in Parameter_Set) return Positive;

   --  Return the size in bytes of a ciphertext for the parameter set
   --  (32 * (du*k + dv)).
   function Ciphertext_Size (Set : in Parameter_Set) return Positive;

   --  Size in bytes of the seed used to generate a private key.
   Seed_Size : constant := 32;

   --  Size in bytes of the shared secret.
   Shared_Secret_Size : constant := 32;

   --  Sizes in bytes of the ML-KEM-768 public key, private key and
   --  ciphertext (FIPS 203, Table 1).
   ML_KEM_768_Public_Key_Size  : constant := 1184;
   ML_KEM_768_Private_Key_Size : constant := 2400;
   ML_KEM_768_Ciphertext_Size   : constant := 1088;

   --  An ML-KEM-768 private key: the bit-packed decapsulation key, safely erased.
   subtype Private_Key is Util.Encoders.Secret_Key (Length => ML_KEM_768_Private_Key_Size);

   --  An ML-KEM-768 public key (encapsulation key).
   subtype Public_Key is Ada.Streams.Stream_Element_Array (1 .. ML_KEM_768_Public_Key_Size);

   --  An ML-KEM-768 ciphertext.
   subtype Ciphertext is Ada.Streams.Stream_Element_Array (1 .. ML_KEM_768_Ciphertext_Size);

   --  The 32-byte shared secret.
   subtype Shared_Secret is Ada.Streams.Stream_Element_Array (1 .. Shared_Secret_Size);

   --  Create a new random ML-KEM-768 private key using the given random
   --  generator (FIPS 203, ML-KEM.KeyGen).
   procedure Create_Private_Key (Gen : in out Util.Encoders.Random.Generator'Class;
                                 Key : out Private_Key);

   --  Create an ML-KEM-768 private key from a 32-byte seed (FIPS 203,
   --  ML-KEM.KeyGen with z = 0).  This is mainly useful for tests.
   procedure Create_Private_Key (Seed : in Ada.Streams.Stream_Element_Array;
                                 Key  : out Private_Key)
     with Pre => Seed'Length = Seed_Size;

   --  Create an ML-KEM-768 private key from a 32-byte seed d and a 32-byte
   --  value z (FIPS 203, ML-KEM.KeyGen_internal).  Mainly useful for tests.
   procedure Create_Private_Key (Seed : in Ada.Streams.Stream_Element_Array;
                                 Z    : in Ada.Streams.Stream_Element_Array;
                                 Key  : out Private_Key)
     with Pre => Seed'Length = Seed_Size and Z'Length = Seed_Size;

   --  Derive the public key associated with the private key (FIPS 203,
   --  ML-KEM.KeyGen).
   function Get_Public_Key (Key : in Private_Key) return Public_Key;

   --  Load an ML-KEM-768 private key from its raw 2400-byte representation
   --  as returned by `Save_Private_Key`.  Raises **Encoding_Error** if the
   --  data does not have the expected 2400-byte length.
   function Load_Private_Key (Data : in Ada.Streams.Stream_Element_Array) return Private_Key;

   --  Return the raw 2400-byte representation of the private key so that it
   --  can be saved in a file and loaded back with `Load_Private_Key`.
   function Save_Private_Key (Key : in Private_Key) return Ada.Streams.Stream_Element_Array;

   --  Encapsulate a random shared secret under the public key using the given
   --  random generator (FIPS 203, ML-KEM.Encaps): a random 32-byte message is
   --  drawn from **Gen**, the ciphertext is returned in **Ciphertext** and
   --  the shared secret in **Shared**.
   procedure Encaps (Pub : in Public_Key;
                     Gen : in out Util.Encoders.Random.Generator'Class;
                     Shared : out Shared_Secret;
                     Ct     : out Ciphertext);

   --  Encapsulate the given 32-byte message under the public key (FIPS 203,
   --  ML-KEM.Encaps with a deterministic message; useful for tests).
   procedure Encaps (Pub     : in Public_Key;
                     Message : in Ada.Streams.Stream_Element_Array;
                     Shared  : out Shared_Secret;
                     Ct      : out Ciphertext)
     with Pre => Message'Length = Shared_Secret_Size;

   --  Decapsulate the ciphertext with the private key and return the shared
   --  secret (FIPS 203, ML-KEM.Decaps with implicit rejection).
   --  Raises **Encoding_Error** if the ciphertext does not have the
   --  expected 1088-byte length.
   function Decaps (Key : in Private_Key;
                    Ct  : in Ada.Streams.Stream_Element_Array) return Shared_Secret;

end Util.Encoders.MLKEM;
