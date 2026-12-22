-----------------------------------------------------------------------
--  mlkem_decrypt -- Decrypt a file encrypted by mlkem_crypt (ML-KEM-768)
--  Copyright (C) 2026 Stephane Carrez
--  Written by Stephane Carrez (Stephane.Carrez@gmail.com)
--  SPDX-License-Identifier: Apache-2.0
-----------------------------------------------------------------------
with Ada.Command_Line;
with Ada.Directories;
with Ada.IO_Exceptions;
with Ada.Streams;
with Ada.Streams.Stream_IO;
with Ada.Text_IO;
with Util.Encoders;
with Util.Encoders.AEAD;
with Util.Encoders.MLKEM;
with Util.Streams.AEAD;
with Util.Streams.Files;

--  Decrypt a file produced by `mlkem_crypt`: the ML-KEM-768 ciphertext in
--  the file header is decapsulated with the recipient private key (FIPS 203)
--  to recover the 32-byte shared secret, which is then used as the
--  ChaCha20-Poly1305 AEAD key (RFC 8439) to decrypt and verify the file
--  content.  The header is passed as additional authenticated data (AAD).
--  If the Poly1305 tag verification fails (wrong key or corrupted file),
--  `Util.Encoders.Encoding_Error` is raised, the partial output file is
--  removed and the exit status is set to 1.  See `mlkem_crypt` for the
--  description of the file format.
procedure MLKEM_Decrypt is

   use Ada.Streams;
   use Ada.Text_IO;
   use type Ada.Streams.Stream_IO.Count;

   Magic   : constant Stream_Element_Array (1 .. 4) := [77, 76, 75, 77]; --  "MLKM"
   Version : constant Stream_Element := 2;

   Ct_Size : constant := Util.Encoders.MLKEM.ML_KEM_768_Ciphertext_Size;

   Usage : constant String
     := "Usage: mlkem_decrypt private-key-file input-file output-file";

   --  Read a whole binary file.
   function Read_File (Path : in String) return Stream_Element_Array;

   function Decrypt_File (Key_Path    : in String;
                          Source      : in String;
                          Destination : in String) return Boolean;

   --  Read a whole binary file.
   function Read_File (Path : in String) return Stream_Element_Array is
      F    : Stream_IO.File_Type;
      Size : Stream_IO.Count;
   begin
      Stream_IO.Open (F, Stream_IO.In_File, Path);
      Size := Stream_IO.Size (F);
      if Size = 0 then
         Stream_IO.Close (F);
         return [1 .. 0 => 0];
      end if;
      declare
         Buf  : Stream_Element_Array (1 .. Stream_Element_Offset (Size));
         Last : Stream_Element_Offset;
      begin
         Stream_IO.Read (F, Buf, Last);
         Stream_IO.Close (F);
         return Buf (Buf'First .. Last);
      end;
   end Read_File;

   function Decrypt_File (Key_Path    : in String;
                          Source      : in String;
                          Destination : in String) return Boolean is
      Key_Data   : constant Stream_Element_Array := Read_File (Key_Path);
      Shared     : Util.Encoders.MLKEM.Shared_Secret;
      AEAD_Key   : Util.Encoders.Secret_Key (Length => Util.Encoders.AEAD.Key_Size);
      Header     : Stream_Element_Array
        (1 .. 5 + Ct_Size + Util.Encoders.AEAD.Nonce_Size);
      Last       : Stream_Element_Offset;
      In_Stream  : aliased Util.Streams.Files.File_Stream;
      Out_Stream : aliased Util.Streams.Files.File_Stream;
      Decipher   : aliased Util.Streams.AEAD.Decoding_Stream;
   begin
      if Key_Data'Length /= Util.Encoders.MLKEM.ML_KEM_768_Private_Key_Size then
         Put_Line (Standard_Error, "mlkem_decrypt: " & Key_Path
                   & " is not a ML-KEM-768 private key ("
                   & Key_Data'Length'Image & " bytes)");
         return False;
      end if;
      --  Read and check the file header.
      In_Stream.Open (Stream_IO.In_File, Source);
      In_Stream.Read (Header, Last);
      if Last /= Header'Last
        or else Header (1 .. 4) /= Magic
        or else Header (5) /= Version
      then
         Put_Line (Standard_Error, "mlkem_decrypt: " & Source
                   & " is not a mlkem_crypt file");
         return False;
      end if;

      --  Decapsulate the shared secret and setup the AEAD key.
      declare
         Key : constant Util.Encoders.MLKEM.Private_Key
           := Util.Encoders.MLKEM.Load_Private_Key (Key_Data);
      begin
         Shared := Util.Encoders.MLKEM.Decaps (Key, Header (6 .. 5 + Ct_Size));
      end;
      Util.Encoders.Create (Shared, AEAD_Key);

      --  Setup decipher -> output file streams: the decipher reads the
      --  remaining input (ciphertext || tag) and produces the plaintext.
      Out_Stream.Create (Mode => Stream_IO.Out_File, Name => Destination);
      Decipher.Consumes (Input => In_Stream'Unchecked_Access, Size => 32768);
      Decipher.Set_Key (Secret => AEAD_Key);
      Decipher.Set_Nonce (Nonce12 => Header (6 + Ct_Size .. Header'Last));
      --  The header must match the one used when encrypting the stream.
      Decipher.Update_AAD (Header);

      --  Read the decipher stream and write the plaintext to the output.
      --  The Poly1305 tag is verified when the input is exhausted; the
      --  read raises Encoding_Error when the tag is invalid.
      declare
         Buf  : Stream_Element_Array (1 .. 4096);
         Last : Stream_Element_Offset;
      begin
         loop
            Decipher.Read (Buf, Last);
            exit when Last < Buf'First;
            Out_Stream.Write (Buf (Buf'First .. Last));
         end loop;
      end;
      In_Stream.Close;
      Out_Stream.Close;
      return True;
   end Decrypt_File;

begin
   if Ada.Command_Line.Argument_Count /= 3 then
      Put_Line (Usage);
      return;
   end if;

   declare
      Destination : constant String := Ada.Command_Line.Argument (3);
   begin
      if Decrypt_File (Key_Path    => Ada.Command_Line.Argument (1),
                       Source      => Ada.Command_Line.Argument (2),
                       Destination => Destination)
      then
         Put_Line ("Decrypted " & Ada.Command_Line.Argument (2)
                   & " into " & Destination);
      else
         Ada.Command_Line.Set_Exit_Status (1);
      end if;
   end;
exception
   when Util.Encoders.Encoding_Error =>
      --  The Poly1305 tag verification failed: remove the partial output.
      Put_Line (Standard_Error, "mlkem_decrypt: authentication failed "
                & "(wrong key or corrupted file)");
      if Ada.Directories.Exists (Ada.Command_Line.Argument (3)) then
         Ada.Directories.Delete_File (Ada.Command_Line.Argument (3));
      end if;
      Ada.Command_Line.Set_Exit_Status (1);
   when Ada.IO_Exceptions.Name_Error | Ada.IO_Exceptions.Data_Error =>
      Put_Line (Standard_Error, "mlkem_decrypt: invalid key or file");
      Ada.Command_Line.Set_Exit_Status (1);
end MLKEM_Decrypt;
