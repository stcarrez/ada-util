-----------------------------------------------------------------------
--  util-encoders-sha3 -- SHA-3 hash and SHAKE extendable-output functions
--  Copyright (C) 2026 Stephane Carrez
--  Written by Stephane Carrez (Stephane.Carrez@gmail.com)
--  SPDX-License-Identifier: Apache-2.0
-----------------------------------------------------------------------

package body Util.Encoders.SHA3 is

   use type Interfaces.Unsigned_64;

   --  Keccak-f[1600] round constants (FIPS 202).
   RC : constant array (0 .. 23) of Interfaces.Unsigned_64 :=
     [16#0000_0000_0000_0001#, 16#0000_0000_0000_8082#,
      16#8000_0000_0000_808A#, 16#8000_0000_8000_8000#,
      16#0000_0000_0000_808B#, 16#0000_0000_8000_0001#,
      16#8000_0000_8000_8081#, 16#8000_0000_0000_8009#,
      16#0000_0000_0000_008A#, 16#0000_0000_0000_0088#,
      16#0000_0000_8000_8009#, 16#0000_0000_8000_000A#,
      16#0000_0000_8000_808B#, 16#8000_0000_0000_008B#,
      16#8000_0000_0000_8089#, 16#8000_0000_0000_8003#,
      16#8000_0000_0000_8002#, 16#8000_0000_0000_0080#,
      16#0000_0000_0000_800A#, 16#8000_0000_8000_000A#,
      16#8000_0000_8000_8081#, 16#8000_0000_0000_8080#,
      16#0000_0000_8000_0001#, 16#8000_0000_8000_8008#];

   --  Rotation offsets r[X][Y] of the rho step (FIPS 202, Table 2).
   Rot : constant array (0 .. 4, 0 .. 4) of Natural :=
     [[0, 36, 3, 41, 18],
      [1, 44, 10, 45, 2],
      [62, 6, 43, 15, 61],
      [28, 55, 25, 21, 56],
      [27, 20, 39, 8, 14]];

   function Load_LE64 (Data   : in Ada.Streams.Stream_Element_Array;
                       Offset : in Ada.Streams.Stream_Element_Offset)
                       return Interfaces.Unsigned_64;

   procedure Keccak_F (S : in out State_Array);

   procedure Absorb_Byte (C : in out Context;
                          B : in Ada.Streams.Stream_Element);

   --  ------------------------------
   --  Load a 64-bit little-endian value from the byte array <b>Data</b> starting
   --  at position <b>Offset</b>.
   --  ------------------------------
   function Load_LE64 (Data   : in Ada.Streams.Stream_Element_Array;
                       Offset : in Ada.Streams.Stream_Element_Offset)
                       return Interfaces.Unsigned_64 is
      use Interfaces;
   begin
      return Unsigned_64 (Data (Offset))
        or Shift_Left (Unsigned_64 (Data (Offset + 1)), 8)
        or Shift_Left (Unsigned_64 (Data (Offset + 2)), 16)
        or Shift_Left (Unsigned_64 (Data (Offset + 3)), 24)
        or Shift_Left (Unsigned_64 (Data (Offset + 4)), 32)
        or Shift_Left (Unsigned_64 (Data (Offset + 5)), 40)
        or Shift_Left (Unsigned_64 (Data (Offset + 6)), 48)
        or Shift_Left (Unsigned_64 (Data (Offset + 7)), 56);
   end Load_LE64;
   pragma Inline_Always (Load_LE64);

   --  ------------------------------
   --  The Keccak-f[1600] permutation (FIPS 202).
   --  ------------------------------
   procedure Keccak_F (S : in out State_Array) is
      C, D : array (0 .. 4) of Interfaces.Unsigned_64;
      B    : State_Array;
   begin
      for Round in 0 .. 23 loop
         --  theta
         for X in 0 .. 4 loop
            C (X) := S (X) xor S (X + 5) xor S (X + 10) xor S (X + 15) xor S (X + 20);
         end loop;
         for X in 0 .. 4 loop
            D (X) := C ((X + 4) mod 5) xor Interfaces.Rotate_Left (C ((X + 1) mod 5), 1);
         end loop;
         for Y in 0 .. 4 loop
            for X in 0 .. 4 loop
               S (X + 5 * Y) := S (X + 5 * Y) xor D (X);
            end loop;
         end loop;

         --  rho and pi
         for Y in 0 .. 4 loop
            for X in 0 .. 4 loop
               B (Y + 5 * ((2 * X + 3 * Y) mod 5)) :=
                 Interfaces.Rotate_Left (S (X + 5 * Y), Rot (X, Y));
            end loop;
         end loop;

         --  chi
         for Y in 0 .. 4 loop
            for X in 0 .. 4 loop
               S (X + 5 * Y) := B (X + 5 * Y)
                 xor ((not B ((X + 1) mod 5 + 5 * Y)) and B ((X + 2) mod 5 + 5 * Y));
            end loop;
         end loop;

         --  iota
         S (0) := S (0) xor RC (Round);
      end loop;
   end Keccak_F;
   pragma Inline (Keccak_F);

   --  ------------------------------
   --  Return the rate in bytes of the Keccak sponge for the algorithm.
   --  ------------------------------
   function Rate (Algo : in Algorithm) return Positive is
   begin
      case Algo is
         when SHA3_224  => return 144;
         when SHA3_256  => return 136;
         when SHA3_384  => return 104;
         when SHA3_512  => return 72;
         when SHAKE_128 => return 168;
         when SHAKE_256 => return 136;
      end case;
   end Rate;

   --  ------------------------------
   --  Return the digest size in bytes for the SHA3 algorithms.
   --  ------------------------------
   function Digest_Size (Algo : in Algorithm) return Natural is
   begin
      case Algo is
         when SHA3_224  => return 28;
         when SHA3_256  => return 32;
         when SHA3_384  => return 48;
         when SHA3_512  => return 64;
         when SHAKE_128 | SHAKE_256 => return 0;
      end case;
   end Digest_Size;

   --  ------------------------------
   --  Returns True for the SHAKE extendable-output functions.
   --  ------------------------------
   function Is_XOF (Algo : in Algorithm) return Boolean is
     (Algo = SHAKE_128 or else Algo = SHAKE_256);

   --  ------------------------------
   --  XOR a byte into the sponge state at the current position (little-endian
   --  mapping of the bytes on the 64-bit lanes).
   --  ------------------------------
   procedure Absorb_Byte (C : in out Context;
                          B : in Ada.Streams.Stream_Element) is
   begin
      C.State (C.Pos / 8) := C.State (C.Pos / 8)
        xor Interfaces.Shift_Left (Interfaces.Unsigned_64 (B), (C.Pos mod 8) * 8);
   end Absorb_Byte;

   --  ------------------------------
   --  Absorb the data in the sponge state.
   --  ------------------------------
   procedure Update (C    : in out Context;
                     Data : in Ada.Streams.Stream_Element_Array) is
      R   : constant Positive := Rate (C.Algo);
      Pos : Natural := C.Pos;
      I   : Ada.Streams.Stream_Element_Offset := Data'First;
   begin
      if C.Done then
         raise Util.Encoders.Encoding_Error with "SHA3 context is in squeeze mode";
      end if;
      while I <= Data'Last loop
         if Pos mod 8 = 0 and then Pos + 8 <= R and then I + 7 <= Data'Last then
            C.State (Pos / 8) := C.State (Pos / 8) xor Load_LE64 (Data, I);
            Pos := Pos + 8;
            I   := I + 8;
         else
            C.State (Pos / 8) := C.State (Pos / 8)
              xor Interfaces.Shift_Left (Interfaces.Unsigned_64 (Data (I)), (Pos mod 8) * 8);
            Pos := Pos + 1;
            I   := I + 1;
         end if;
         if Pos = R then
            Keccak_F (C.State);
            Pos := 0;
         end if;
      end loop;
      C.Pos := Pos;
   end Update;

   --  ------------------------------
   --  Absorb the string in the sponge state.
   --  ------------------------------
   procedure Update (C    : in out Context;
                     Data : in String) is
      subtype Offset is Ada.Streams.Stream_Element_Offset;
      Buf : Ada.Streams.Stream_Element_Array (Offset (Data'First) .. Offset (Data'Last));
      for Buf'Address use Data'Address;
   begin
      Update (C, Buf);
   end Update;

   --  ------------------------------
   --  Finish the absorb phase: apply the FIPS 202 pad10*1 padding.
   --  ------------------------------
   procedure Finish (C : in out Context) is
      R   : constant Positive := Rate (C.Algo);
      Pad : Ada.Streams.Stream_Element;
   begin
      if C.Done then
         raise Util.Encoders.Encoding_Error with "SHA3 padding already applied";
      end if;
      --  Domain separation byte: 0x06 for SHA3, 0x1F for SHAKE (FIPS 202, section 6).
      if Is_XOF (C.Algo) then
         Pad := 16#1F#;
      else
         Pad := 16#06#;
      end if;
      Absorb_Byte (C, Pad);
      C.State ((R - 1) / 8) := C.State ((R - 1) / 8)
        xor Interfaces.Shift_Left (Interfaces.Unsigned_64 (16#80#), ((R - 1) mod 8) * 8);
      Keccak_F (C.State);
      C.Pos  := 0;
      C.Done := True;
   end Finish;

   --  ------------------------------
   --  Finish the absorb phase, extract the digest and reset the context.
   --  ------------------------------
   procedure Finish (C    : in out Context;
                     Hash : out Ada.Streams.Stream_Element_Array) is
   begin
      Finish (C);
      Squeeze (C, Hash);
      Reset (C);
   end Finish;

   --  ------------------------------
   --  Extract output bytes from the sponge.
   --  ------------------------------
   procedure Squeeze (C    : in out Context;
                      Data : out Ada.Streams.Stream_Element_Array) is
      R   : constant Positive := Rate (C.Algo);
      Pos : Natural := C.Pos;
      I   : Ada.Streams.Stream_Element_Offset := Data'First;
   begin
      if not C.Done then
         raise Util.Encoders.Encoding_Error with "SHA3 Finish must be called before Squeeze";
      end if;
      if not Is_XOF (C.Algo) and then Pos + Data'Length > R then
         raise Util.Encoders.Encoding_Error with "SHA3 output is larger than the rate";
      end if;
      while I <= Data'Last loop
         if Pos = R then
            Keccak_F (C.State);
            Pos := 0;
         end if;
         Data (I) := Ada.Streams.Stream_Element'Val
           (Interfaces.Shift_Right (C.State (Pos / 8), (Pos mod 8) * 8) and 16#FF#);
         Pos := Pos + 1;
         I   := I + 1;
      end loop;
      C.Pos := Pos;
   end Squeeze;

   --  ------------------------------
   --  Reset the context to its initial state.
   --  ------------------------------
   procedure Reset (C : in out Context) is
   begin
      C.State := [others => 0];
      C.Pos   := 0;
      C.Done  := False;
   end Reset;

   --  ------------------------------
   --  Compute the digest or the extendable output of the data in a single pass.
   --  ------------------------------
   procedure Hash (Algo : in Algorithm;
                   Data : in Ada.Streams.Stream_Element_Array;
                   Output : out Ada.Streams.Stream_Element_Array) is
      C : Context (Algo);
   begin
      Update (C, Data);
      Finish (C, Output);
   end Hash;

   --  ------------------------------
   --  Compute the digest or the extendable output of the string in a single pass.
   --  ------------------------------
   procedure Hash (Algo : in Algorithm;
                   Data : in String;
                   Output : out Ada.Streams.Stream_Element_Array) is
      C : Context (Algo);
   begin
      Update (C, Data);
      Finish (C, Output);
   end Hash;

end Util.Encoders.SHA3;
