-----------------------------------------------------------------------
--  util-encoders-sha3 -- SHA-3 hash and SHAKE extendable-output functions
--  Copyright (C) 2026 Stephane Carrez
--  Written by Stephane Carrez (Stephane.Carrez@gmail.com)
--  SPDX-License-Identifier: Apache-2.0
-----------------------------------------------------------------------
with Ada.Streams;
with Interfaces;

--  == SHA-3 and SHAKE ==
--  The `Util.Encoders.SHA3` package implements the SHA-3 family of hash functions
--  and the SHAKE extendable-output functions (XOF) defined by FIPS 202.
--  The implementation is written in pure Ada on top of the Keccak-f[1600]
--  permutation and does not depend on any external cryptographic library.
--
--  The SHA-3 hash functions (`SHA3_224`, `SHA3_256`, `SHA3_384`, `SHA3_512`) produce
--  a fixed size digest while the SHAKE functions (`SHAKE_128`, `SHAKE_256`) can
--  produce an output of arbitrary length.
--
--  To compute a SHA3-256 digest, create a context and feed it with the content
--  by calling `Update`.  At the end, get the digest by calling `Finish`:
--
--    Ctx    : Util.Encoders.SHA3.Context (Util.Encoders.SHA3.SHA3_256);
--    Digest : Ada.Streams.Stream_Element_Array (1 .. 32);
--    ...
--      Ctx.Update ("data...");
--      Ctx.Finish (Digest);
--
--  The SHAKE functions are extendable-output functions: after `Finish`, the
--  `Squeeze` procedure can be called several times to extract as many bytes
--  as needed:
--
--    Ctx : Util.Encoders.SHA3.Context (Util.Encoders.SHA3.SHAKE_256);
--    ...
--      Ctx.Update (Data);
--      Ctx.Finish;
--      Ctx.Squeeze (Out1);
--      Ctx.Squeeze (Out2);
--
--  A one-shot `Hash` function is also provided to compute the digest or the
--  XOF output in a single call.
package Util.Encoders.SHA3 with Preelaborate is

   --  The SHA-3 hash functions and the SHAKE extendable-output functions (FIPS 202).
   type Algorithm is (SHA3_224, SHA3_256, SHA3_384, SHA3_512, SHAKE_128, SHAKE_256);

   --  Return the rate in bytes of the Keccak sponge for the algorithm.
   function Rate (Algo : in Algorithm) return Positive;

   --  Return the digest size in bytes for the SHA3 algorithms.
   --  Returns 0 for the SHAKE extendable-output functions.
   function Digest_Size (Algo : in Algorithm) return Natural;

   --  Returns True for the SHAKE extendable-output functions (SHAKE_128, SHAKE_256).
   function Is_XOF (Algo : in Algorithm) return Boolean;

   --  ------------------------------
   --  SHA3/SHAKE context
   --  ------------------------------
   --  The context holds the Keccak-f[1600] sponge state.  A context is created
   --  for a given algorithm (SHA3_256 by default) and can be used directly
   --  with `Update`:
   type Context (Algo : Algorithm := SHA3_256) is tagged limited private;

   --  Absorb the data in the sponge state.
   --  Raises the `Util.Encoders.Encoding_Error` exception if the padding has
   --  already been applied (`Finish` was called).
   procedure Update (C    : in out Context;
                     Data : in Ada.Streams.Stream_Element_Array);

   --  Absorb the string in the sponge state.
   --  Raises the `Util.Encoders.Encoding_Error` exception if the padding has
   --  already been applied (`Finish` was called).
   procedure Update (C    : in out Context;
                     Data : in String);

   --  Finish the absorb phase: apply the FIPS 202 pad10*1 padding with the
   --  domain separation byte (0x06 for SHA3, 0x1F for SHAKE) and switch the
   --  sponge to the squeeze mode.
   --  Raises the `Util.Encoders.Encoding_Error` exception if the padding has
   --  already been applied.
   procedure Finish (C : in out Context);

   --  Finish the absorb phase, extract the digest (or the first bytes of the
   --  output for SHAKE) and reset the context so that it can be reused for a
   --  new message.
   --  For the SHA3 algorithms, `Hash'Length` must be equal to `Digest_Size (C.Algo)`.
   procedure Finish (C    : in out Context;
                     Hash : out Ada.Streams.Stream_Element_Array)
     with Pre => Is_XOF (C.Algo) or else Hash'Length = Digest_Size (C.Algo);

   --  Extract output bytes from the sponge.  The `Finish` procedure must have
   --  been called before.  For the SHA3 algorithms, the total number of extracted
   --  bytes cannot exceed the rate of the sponge; the SHAKE functions can extract
   --  an arbitrary number of bytes.
   --  Raises the `Util.Encoders.Encoding_Error` exception if `Finish` was not
   --  called or if the SHA3 output is larger than the rate.
   procedure Squeeze (C    : in out Context;
                      Data : out Ada.Streams.Stream_Element_Array);

   --  Reset the context to its initial state (with the same algorithm) so that
   --  it can be reused to hash a new message.
   procedure Reset (C : in out Context);

   --  ------------------------------
   --  One-shot hash functions
   --  ------------------------------
   --  Compute the digest (SHA3) or the extendable output (SHAKE) of the data.
   --  For the SHA3 algorithms, `Output'Length` must be equal to `Digest_Size (Algo)`;
   --  for the SHAKE algorithms, `Output'Length` is the desired output length.
   procedure Hash (Algo : in Algorithm;
                   Data : in Ada.Streams.Stream_Element_Array;
                   Output : out Ada.Streams.Stream_Element_Array)
     with Pre => Is_XOF (Algo) or else Output'Length = Digest_Size (Algo);

   --  Compute the digest (SHA3) or the extendable output (SHAKE) of the string.
   --  For the SHA3 algorithms, `Output'Length` must be equal to `Digest_Size (Algo)`;
   --  for the SHAKE algorithms, `Output'Length` is the desired output length.
   procedure Hash (Algo : in Algorithm;
                   Data : in String;
                   Output : out Ada.Streams.Stream_Element_Array)
     with Pre => Is_XOF (Algo) or else Output'Length = Digest_Size (Algo);

private

   --  The Keccak-f[1600] state: 25 lanes of 64 bits, the lane (X, Y) is at index X + 5 * Y.
   type State_Array is array (0 .. 24) of Interfaces.Unsigned_64;

   type Context (Algo : Algorithm := SHA3_256) is tagged limited record
      State : State_Array := [others => 0];
      Pos   : Natural := 0;      --  number of bytes processed in the current block
      Done  : Boolean := False;  --  the padding has been applied
   end record;

end Util.Encoders.SHA3;
