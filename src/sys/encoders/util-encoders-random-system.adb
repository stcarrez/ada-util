-----------------------------------------------------------------------
--  util-encoders-random-system -- System random generator (/dev/urandom)
--  Copyright (C) 2026 Stephane Carrez
--  Written by Stephane Carrez (Stephane.Carrez@gmail.com)
--  SPDX-License-Identifier: Apache-2.0
-----------------------------------------------------------------------

with Ada.Calendar;
with Interfaces.C.Strings;
with Util.Streams.Raw;
with Util.Systems.Os;
with Util.Dates;

package body Util.Encoders.Random.System is

   use type Interfaces.Unsigned_64;
   use type Util.Systems.Os.File_Type;

   --  ------------------------------
   --  Fill the array with random bytes using the system generator.
   --  ------------------------------
   --  ------------------------------
   --  Read random bytes from `/dev/urandom`.
   --  Returns False when the device is not available or the read fails.
   --  ------------------------------
   function Read_Urandom (Into : out Ada.Streams.Stream_Element_Array) return Boolean is
      Path : Interfaces.C.Strings.chars_ptr
        := Interfaces.C.Strings.New_String ("/dev/urandom");
      Fd   : constant Util.Systems.Os.File_Type
        := Util.Systems.Os.Sys_Open (Path, Util.Systems.Os.O_RDONLY, 0);
   begin
      Interfaces.C.Strings.Free (Path);
      if Fd = Util.Systems.Os.NO_FILE then
         return False;
      end if;
      declare
         Stream : Util.Streams.Raw.Raw_Stream;
         Last   : Ada.Streams.Stream_Element_Offset;
      begin
         --  The raw stream owns the descriptor and closes it on finalize.
         Stream.Initialize (Fd);
         Stream.Read (Into, Last);
         while Last < Into'Last loop
            Stream.Read (Into (Last + 1 .. Into'Last), Last);
         end loop;
         return True;
      exception
         when others =>
            return False;
      end;
   end Read_Urandom;

   --  ------------------------------
   --  Fill the array with random bytes using the system generator.
   --  ------------------------------
   overriding
   procedure Generate (Gen  : in out System_Generator;
                       Into : out Ada.Streams.Stream_Element_Array) is
   begin
      if Gen.Use_Dev_Random then
         if Read_Urandom (Into) then
            return;
         end if;
         Gen.Use_Dev_Random := False;
         Gen.Rand.Set_Seed
           (Interfaces.Unsigned_64 (Util.Dates.To_Nanoseconds (Ada.Calendar.Clock)));
      end if;
      Gen.Rand.Generate (Into);
   end Generate;

   --  ------------------------------
   --  Reseed the generator.  With `/dev/urandom` available there is no state to
   --  reseed: just re-enable it, and prime the fallback state from the bytes
   --  we read so that a later fallback starts from a strong state.  When it
   --  is not available, reseed the fallback from the clock.
   --  ------------------------------
   overriding
   procedure Reseed (Gen : in out System_Generator) is
      Buf : Ada.Streams.Stream_Element_Array (0 .. 15);
      S0  : Interfaces.Unsigned_64 := 0;
      S1  : Interfaces.Unsigned_64 := 0;
   begin
      if Read_Urandom (Buf) then
         Gen.Use_Dev_Random := True;
         declare
            M : Interfaces.Unsigned_64 := 1;
         begin
            for I in Ada.Streams.Stream_Element_Offset range 0 .. 7 loop
               S0 := S0 + Interfaces.Unsigned_64 (Buf (I)) * M;
               S1 := S1 + Interfaces.Unsigned_64 (Buf (I + 8)) * M;
               M := M * 256;
            end loop;
         end;
         Gen.Rand.Set_State (S0, S1);
      else
         Gen.Use_Dev_Random := False;
         Gen.Rand.Set_Seed
           (Interfaces.Unsigned_64 (Util.Dates.To_Nanoseconds (Ada.Calendar.Clock)));
      end if;
   end Reseed;

end Util.Encoders.Random.System;
