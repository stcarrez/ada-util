-----------------------------------------------------------------------
--  verify_rsa -- Verify a signature with an RSA public key (RSASSA-PKCS1-v1_5)
--  Copyright (C) 2026 Stephane Carrez
--  Written by Stephane Carrez (Stephane.Carrez@gmail.com)
--  SPDX-License-Identifier: Apache-2.0
-----------------------------------------------------------------------
with Ada.Command_Line;
with Ada.IO_Exceptions;
with Ada.Streams;
with Ada.Streams.Stream_IO;
with Ada.Strings.Unbounded;
with Ada.Text_IO;
with Util.Encoders;
with Util.Encoders.RSA;

--  Verify a signature of a message file with an RSA public key read from a
--  PEM file, mimicking:
--    openssl dgst -sha256 -verify public.pem -signature signature.bin message.txt
procedure Verify_RSA is

   use Ada.Streams;
   use type Ada.Streams.Stream_IO.Count;
   use Ada.Text_IO;
   function Read_Pem (Path : in String) return Stream_Element_Array;
   function Read_File (Path : in String) return Stream_Element_Array;

   Base64 : constant Util.Encoders.Decoder := Util.Encoders.Create (Util.Encoders.BASE_64);

   Usage : constant String
     := "Usage: verify_rsa [-sha256|-sha512] public-key.pem message-file signature-file";

   --  Read a PEM file and return the base64-decoded content (DER) of the
   --  first -----BEGIN ...----- / -----END ...----- block.
   function Read_Pem (Path : in String) return Stream_Element_Array is
      F    : File_Type;
      B64 : Ada.Strings.Unbounded.Unbounded_String;
   begin
      Open (F, In_File, Path);
      while not End_Of_File (F) loop
         declare
            Line : constant String := Get_Line (F);
         begin
            if Line'Length >= 11 and then Line (Line'First .. Line'First + 10) = "-----BEGIN " then
               while not End_Of_File (F) loop
                  declare
                     L : constant String := Get_Line (F);
                  begin
                     exit when L'Length >= 9 and then L (L'First .. L'First + 8) = "-----END ";
                     Ada.Strings.Unbounded.Append (B64, L);
                  end;
               end loop;
               Close (F);
               return Base64.Decode_Binary (Ada.Strings.Unbounded.To_String (B64));
            end if;
         end;
      end loop;
      Close (F);
      raise Ada.IO_Exceptions.Data_Error with "No PEM block found in " & Path;
   end Read_Pem;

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

   Hash  : Util.Encoders.RSA.Hash_Id := Util.Encoders.RSA.SHA_256;
   First : Positive := 1;
begin
   if Ada.Command_Line.Argument_Count not in 3 .. 4 then
      Put_Line (Usage);
      return;
   end if;
   if Ada.Command_Line.Argument_Count = 4 then
      First := 2;
      declare
         Opt : constant String := Ada.Command_Line.Argument (1);
      begin
         if Opt = "-sha256" then
            Hash := Util.Encoders.RSA.SHA_256;
         elsif Opt = "-sha512" then
            Hash := Util.Encoders.RSA.SHA_512;
         else
            Put_Line (Usage);
            return;
         end if;
      end;
   end if;

   declare
      Pub     : constant Util.Encoders.RSA.Public_Key
        := Util.Encoders.RSA.Load_Public_Key (Read_Pem (Ada.Command_Line.Argument (First)));
      Message : constant Stream_Element_Array
        := Read_File (Ada.Command_Line.Argument (First + 1));
      Sig     : constant Stream_Element_Array
        := Read_File (Ada.Command_Line.Argument (First + 2));
      Ok      : constant Boolean
        := Util.Encoders.RSA.Verify (Pub, Message, Sig, Hash);
   begin
      if Ok then
         Put_Line ("Verified OK");
      else
         Put_Line ("Verification Failure");
         Ada.Command_Line.Set_Exit_Status (1);
      end if;
   end;
exception
   when Util.Encoders.Encoding_Error | Ada.IO_Exceptions.Name_Error
      | Ada.IO_Exceptions.Data_Error =>
      Put_Line (Standard_Error, "verify_rsa: invalid key or file");
      Ada.Command_Line.Set_Exit_Status (1);
end Verify_RSA;
