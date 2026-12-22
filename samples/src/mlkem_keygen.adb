-----------------------------------------------------------------------
--  mlkem_keygen -- Generate an ML-KEM-768 key pair
--  Copyright (C) 2026 Stephane Carrez
--  Written by Stephane Carrez (Stephane.Carrez@gmail.com)
--  SPDX-License-Identifier: Apache-2.0
-----------------------------------------------------------------------
with Ada.Command_Line;
with Ada.IO_Exceptions;
with Ada.Streams;
with Ada.Streams.Stream_IO;
with Ada.Text_IO;
with Util.Encoders.MLKEM;
with Util.Encoders.Random.Secure;
with Util.Encoders.Random.System;

--  Generate a new ML-KEM-768 key pair (FIPS 203) and write the private key
--  (2400 bytes) and the public key (1184 bytes) in two raw binary files.
--  The public key file is given to `mlkem_crypt` to encrypt files for the
--  owner of the private key, which is used by `mlkem_decrypt`.
--
--  The key is drawn from a cryptographically secure generator: the
--  ChaCha20-based `Util.Encoders.Random.Secure` generator seeded from the
--  operating system random source (`/dev/urandom`).
procedure MLKEM_Keygen is

   use Ada.Streams;
   use Ada.Text_IO;

   --  A cryptographically secure random generator seeded from the system
   --  random source through the ChaCha20 stream cipher (RFC 8439).
   package Secure_Random is
     new Util.Encoders.Random.Secure
       (Random_Generator => Util.Encoders.Random.System.System_Generator);

   Usage : constant String
     := "Usage: mlkem_keygen private-key-file public-key-file";

   --  Write a binary file.
   procedure Write_File (Path : in String; Data : in Stream_Element_Array) is
      F : Stream_IO.File_Type;
   begin
      Stream_IO.Create (F, Stream_IO.Out_File, Path);
      Stream_IO.Write (F, Data);
      Stream_IO.Close (F);
   end Write_File;

begin
   if Ada.Command_Line.Argument_Count /= 2 then
      Put_Line (Usage);
      return;
   end if;

   declare
      Gen : Secure_Random.Secure_Generator;
      Key : Util.Encoders.MLKEM.Private_Key;
   begin
      Util.Encoders.MLKEM.Create_Private_Key (Gen, Key);
      Write_File (Ada.Command_Line.Argument (1),
                  Util.Encoders.MLKEM.Save_Private_Key (Key));
      Write_File (Ada.Command_Line.Argument (2),
                  Util.Encoders.MLKEM.Get_Public_Key (Key));
      Put_Line ("Private key written to " & Ada.Command_Line.Argument (1)
                & " (" & Util.Encoders.MLKEM.ML_KEM_768_Private_Key_Size'Image
                & " bytes)");
      Put_Line ("Public key written to " & Ada.Command_Line.Argument (2)
                & " (" & Util.Encoders.MLKEM.ML_KEM_768_Public_Key_Size'Image
                & " bytes)");
   end;
exception
   when Ada.IO_Exceptions.Name_Error | Ada.IO_Exceptions.Data_Error =>
      Put_Line (Standard_Error, "mlkem_keygen: cannot write key file");
      Ada.Command_Line.Set_Exit_Status (1);
end MLKEM_Keygen;
