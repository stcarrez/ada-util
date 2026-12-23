-----------------------------------------------------------------------
--  util-encoders-random-xorshiftr -- Xorshift128+ pseudo random generator
--  Copyright (C) 2026 Stephane Carrez
--  Written by Stephane Carrez (Stephane.Carrez@gmail.com)
--  SPDX-License-Identifier: Apache-2.0
-----------------------------------------------------------------------

with Ada.Streams;
with Interfaces;

--  === Xorshift+ random generator ===
--  The `Util.Encoders.Random.Xorshiftr` package provides the
--  `Xorshiftr_Generator` type implementing the `Generator` interface with the
--  xorshift128+ algorithm (Sebastiano Vigna, *An experimental exploration of
--  Marsaglia's xorshift generators, scrambled*, 2014).  The generator has a
--  128-bit state and a period of 2^128 - 1.  It is fast but **not** suitable
--  for cryptographic use; use `Util.Encoders.Random.Secure` for that.
package Util.Encoders.Random.Xorshiftr is

   --  The xorshift128+ random generator.
   type Xorshiftr_Generator is limited new Generator with private;

   --  Set the 128-bit generator state directly.  The state must not be zero.
   procedure Set_State (Gen : in out Xorshiftr_Generator;
                        S0  : in     Interfaces.Unsigned_64;
                        S1  : in     Interfaces.Unsigned_64);

   --  Seed the generator from a 64-bit seed.  The seed is expanded to the
   --  128-bit state with the SplitMix64 generator.
   procedure Set_Seed (Gen  : in out Xorshiftr_Generator;
                       Seed : in     Interfaces.Unsigned_64);

   --  Return the next 64-bit pseudo random value.
   function Next (Gen : in out Xorshiftr_Generator) return Interfaces.Unsigned_64;

   --  Fill the array with pseudo random bytes (little-endian 64-bit words).
   overriding
   procedure Generate (Gen  : in out Xorshiftr_Generator;
                       Into : out Ada.Streams.Stream_Element_Array);

   --  Reseed the generator state by mixing the clock (in nanoseconds) and the
   --  generator address into the current state (through SplitMix64).  This
   --  gives a best-effort refresh; for cryptographic use, wrap the generator
   --  with `Util.Encoders.Random.Secure` on top of `Util.Encoders.Random.System`
   --  so that the state is refreshed from the operating system random source.
   overriding
   procedure Reseed (Gen : in out Xorshiftr_Generator);

private

   type State_Array is array (0 .. 1) of Interfaces.Unsigned_64;

   type Xorshiftr_Generator is limited new Generator with record
      S : State_Array := [1, 2];
   end record;

end Util.Encoders.Random.Xorshiftr;
