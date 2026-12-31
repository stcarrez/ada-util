-----------------------------------------------------------------------
--  sign_ed25519 -- Sign a file with an Ed25519 private key (RFC 8032)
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
with Util.Encoders.Ed25519;

--  Sign a message file with an Ed25519 private key read from a PEM file,
--  mimicking: openssl pkeyutl -sign -inkey private.pem -rawin -in message.txt
--             -out signature.bin
procedure Sign_Ed25519 is

   use Ada.Streams;
   use type Ada.Streams.Stream_IO.Count;
   use Ada.Text_IO;
   function Read_Pem (Path : in String) return Stream_Element_Array;
   function Read_File (Path : in String) return Stream_Element_Array;
   procedure Write_File (Path : in String; Data : in Stream_Element_Array);

   Base64 : constant Util.Encoders.Decoder := Util.Encoders.Create (Util.Encoders.BASE_64);

   Usage : constant String
     := "Usage: sign_ed25519 private-key.pem message-file signature-file";

   --  Read a PEM file and return the base64-decoded content (DER) of the
   --  first -----BEGIN ...----- / -----END ...----- block.
   function Read_Pem (Path : in String) return Stream_Element_Array is
      F    : File_Type;
      B64  : Ada.Strings.Unbounded.Unbounded_String;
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

   --  Write a binary file.
   procedure Write_File (Path : in String; Data : in Stream_Element_Array) is
      F : Stream_IO.File_Type;
   begin
      Stream_IO.Create (F, Stream_IO.Out_File, Path);
      Stream_IO.Write (F, Data);
      Stream_IO.Close (F);
   end Write_File;

begin
   if Ada.Command_Line.Argument_Count /= 3 then
      Put_Line (Usage);
      return;
   end if;

   declare
      Priv    : constant Util.Encoders.Ed25519.Private_Key
        := Util.Encoders.Ed25519.Load_Private_Key
             (Read_Pem (Ada.Command_Line.Argument (1)));
      Message : constant Stream_Element_Array
        := Read_File (Ada.Command_Line.Argument (2));
      Sig     : constant Util.Encoders.Ed25519.Signature
        := Util.Encoders.Ed25519.Sign (Priv, Message);
   begin
      Write_File (Ada.Command_Line.Argument (3), Sig);
      Put_Line ("Signature written to " & Ada.Command_Line.Argument (3)
                & " (" & Sig'Length'Image & " bytes)");
   end;
exception
   when Util.Encoders.Encoding_Error | Ada.IO_Exceptions.Name_Error
      | Ada.IO_Exceptions.Data_Error =>
      Put_Line (Standard_Error, "sign_ed25519: invalid key or file");
      Ada.Command_Line.Set_Exit_Status (1);
end Sign_Ed25519;
