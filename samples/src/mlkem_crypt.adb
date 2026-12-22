-----------------------------------------------------------------------
--  mlkem_crypt -- Encrypt a file using ML-KEM-768 hybrid encryption
--  Copyright (C) 2026 Stephane Carrez
--  Written by Stephane Carrez (Stephane.Carrez@gmail.com)
--  SPDX-License-Identifier: Apache-2.0
-----------------------------------------------------------------------
with Ada.Command_Line;
with Ada.IO_Exceptions;
with Ada.Streams;
with Ada.Streams.Stream_IO;
with Ada.Text_IO;
with Util.Encoders;
with Util.Encoders.AEAD;
with Util.Encoders.MLKEM;
with Util.Encoders.Random.System;
with Util.Streams;
with Util.Streams.AEAD;
with Util.Streams.Files;

--  Encrypt a file for a recipient by using hybrid post-quantum encryption:
--  a random 32-byte shared secret is encapsulated under the recipient
--  ML-KEM-768 public key (FIPS 203) and is used as the ChaCha20-Poly1305
--  AEAD key (RFC 8439) to encrypt and authenticate the file.  The output
--  file contains a small header followed by the AEAD ciphertext and tag:
--
--    offset 0 .. 3       magic "MLKM"
--    offset 4            format version (2)
--    offset 5 .. 1092    ML-KEM-768 ciphertext (1088 bytes)
--    offset 1093 .. 1104 AEAD nonce (12 bytes)
--    offset 1105 ..      AEAD ciphertext || 16-byte Poly1305 tag
--
--  The header is used as additional authenticated data (AAD) so that the
--  ML-KEM ciphertext is covered by the Poly1305 tag.  Use `mlkem_decrypt`
--  with the recipient private key to decrypt the file.
procedure MLKEM_Crypt is

   use Ada.Streams;
   use Ada.Text_IO;
   use type Ada.Streams.Stream_IO.Count;

   Magic   : constant Stream_Element_Array (1 .. 4) := [77, 76, 75, 77]; --  "MLKM"
   Version : constant Stream_Element := 2;

   Ct_Size : constant := Util.Encoders.MLKEM.ML_KEM_768_Ciphertext_Size;

   Usage : constant String
     := "Usage: mlkem_crypt public-key-file input-file output-file";

   --  Read a whole binary file.
   function Read_File (Path : in String) return Stream_Element_Array;

   function Crypt_File (Pub_Path    : in String;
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

   function Crypt_File (Pub_Path    : in String;
                        Source      : in String;
                        Destination : in String) return Boolean is
      Pub_Data   : constant Stream_Element_Array := Read_File (Pub_Path);
      Gen        : Util.Encoders.Random.System.System_Generator;
      Shared     : Util.Encoders.MLKEM.Shared_Secret;
      Ct         : Util.Encoders.MLKEM.Ciphertext;
      Nonce      : Util.Encoders.AEAD.Nonce;
      Key        : Util.Encoders.Secret_Key (Length => Util.Encoders.AEAD.Key_Size);
      Header     : Stream_Element_Array (1 .. 5 + Ct_Size + Nonce'Length);
      In_Stream  : aliased Util.Streams.Files.File_Stream;
      Out_Stream : aliased Util.Streams.Files.File_Stream;
      Cipher     : aliased Util.Streams.AEAD.Encoding_Stream;
   begin
      if Pub_Data'Length /= Util.Encoders.MLKEM.ML_KEM_768_Public_Key_Size then
         Put_Line (Standard_Error, "mlkem_crypt: " & Pub_Path
                   & " is not a ML-KEM-768 public key ("
                   & Pub_Data'Length'Image & " bytes)");
         return False;
      end if;
      declare
         Pub : constant Util.Encoders.MLKEM.Public_Key
           := Pub_Data (Pub_Data'First .. Pub_Data'Last);
      begin
         --  Encapsulate a random shared secret under the public key.
         Util.Encoders.MLKEM.Encaps (Pub, Gen, Shared, Ct);
      end;

      --  Draw the AEAD nonce and setup the AEAD key from the shared secret.
      Gen.Generate (Nonce);
      Util.Encoders.Create (Shared, Key);

      --  Build the file header: magic, version, ML-KEM ciphertext, nonce.
      Header (1 .. 4) := Magic;
      Header (5) := Version;
      Header (6 .. 5 + Ct_Size) := Ct;
      Header (6 + Ct_Size .. Header'Last) := Nonce;

      --  Setup file -> cipher -> output file streams.
      In_Stream.Open (Stream_IO.In_File, Source);
      Out_Stream.Create (Mode => Stream_IO.Out_File, Name => Destination);
      Out_Stream.Write (Header);
      Cipher.Produces (Output => Out_Stream'Unchecked_Access, Size => 32768);
      Cipher.Set_Key (Secret => Key);
      Cipher.Set_Nonce (Nonce12 => Nonce);
      --  Authenticate the header (including the ML-KEM ciphertext).
      Cipher.Update_AAD (Header);

      --  Copy input to output through the cipher, then close the cipher
      --  stream so that the 16-byte Poly1305 tag is appended to the file.
      Util.Streams.Copy (From => In_Stream, Into => Cipher);
      Cipher.Close;
      In_Stream.Close;
      return True;
   end Crypt_File;

begin
   if Ada.Command_Line.Argument_Count /= 3 then
      Put_Line (Usage);
      return;
   end if;

   if Crypt_File (Pub_Path    => Ada.Command_Line.Argument (1),
                  Source      => Ada.Command_Line.Argument (2),
                  Destination => Ada.Command_Line.Argument (3))
   then
      Put_Line ("Encrypted " & Ada.Command_Line.Argument (2)
                & " into " & Ada.Command_Line.Argument (3));
   else
      Ada.Command_Line.Set_Exit_Status (1);
   end if;
exception
   when Util.Encoders.Encoding_Error | Ada.IO_Exceptions.Name_Error
      | Ada.IO_Exceptions.Data_Error =>
      Put_Line (Standard_Error, "mlkem_crypt: invalid key or file");
      Ada.Command_Line.Set_Exit_Status (1);
end MLKEM_Crypt;
