-----------------------------------------------------------------------
--  util-encoders-der -- DER (ASN.1) decoding and encoding (RFC 5280, X.690)
--  Copyright (C) 2026 Stephane Carrez
--  Written by Stephane Carrez (Stephane.Carrez@gmail.com)
--  SPDX-License-Identifier: Apache-2.0
-----------------------------------------------------------------------

with Interfaces;

package body Util.Encoders.DER is

   use type Interfaces.Unsigned_64;

   --  ====================== Reader ======================

   procedure Get_Header (Data : in Ada.Streams.Stream_Element_Array;
                         Pos  : in out Ada.Streams.Stream_Element_Offset;
                         Tag  : out Tag_Type;
                         Len  : out Ada.Streams.Stream_Element_Offset) is
      C : Tag_Type;
   begin
      if Pos > Data'Last then
         raise Encoding_Error with "Truncated DER data";
      end if;
      Tag := Data (Pos);
      Pos := Pos + 1;
      if Pos > Data'Last then
         raise Encoding_Error with "Truncated DER length";
      end if;
      C := Data (Pos);
      if (C and 16#80#) = 0 then
         Len := Ada.Streams.Stream_Element_Offset (C);
         Pos := Pos + 1;
      else
         declare
            Count : constant Natural := Natural (C and 16#7F#);
         begin
            if Count = 0 or else Count > 4 then
               raise Encoding_Error with "Invalid DER length";
            end if;
            Pos := Pos + 1;
            Len := 0;
            for I in 1 .. Count loop
               if Pos > Data'Last then
                  raise Encoding_Error with "Truncated DER length";
               end if;
               Len := Len * 256 + Ada.Streams.Stream_Element_Offset (Data (Pos));
               Pos := Pos + 1;
            end loop;
         end;
      end if;
      if Len > 0 and then Pos + Len - 1 > Data'Last then
         raise Encoding_Error with "Truncated DER content";
      end if;
   end Get_Header;

   function Peek_Tag (Data : in Ada.Streams.Stream_Element_Array;
                      Pos  : in Ada.Streams.Stream_Element_Offset) return Tag_Type is
   begin
      if Pos > Data'Last then
         raise Encoding_Error with "Truncated DER data";
      end if;
      return Data (Pos);
   end Peek_Tag;

   function Get_Content (Data : in Ada.Streams.Stream_Element_Array;
                         Pos  : in Ada.Streams.Stream_Element_Offset;
                         Len  : in Ada.Streams.Stream_Element_Offset)
                         return Ada.Streams.Stream_Element_Array is
     (Data (Pos .. Pos + Len - 1));

   procedure Check_Tag (Tag      : in Tag_Type;
                        Expected : in Tag_Type;
                        Message  : in String) is
   begin
      if Tag /= Expected then
         raise Encoding_Error with Message;
      end if;
   end Check_Tag;

   function Get_Integer (Data : in Ada.Streams.Stream_Element_Array;
                         Pos  : in out Ada.Streams.Stream_Element_Offset)
                         return Ada.Streams.Stream_Element_Array is
      Tag : Tag_Type;
      Len : Ada.Streams.Stream_Element_Offset;
   begin
      Get_Header (Data, Pos, Tag, Len);
      Check_Tag (Tag, TAG_INTEGER, "Expected a DER INTEGER");
      declare
         R : constant Ada.Streams.Stream_Element_Array := Get_Content (Data, Pos, Len);
      begin
         Pos := Pos + Len;
         return R;
      end;
   end Get_Integer;

   function Get_OID (Data : in Ada.Streams.Stream_Element_Array;
                     Pos  : in out Ada.Streams.Stream_Element_Offset)
                     return Ada.Streams.Stream_Element_Array is
      Tag : Tag_Type;
      Len : Ada.Streams.Stream_Element_Offset;
   begin
      Get_Header (Data, Pos, Tag, Len);
      Check_Tag (Tag, TAG_OID, "Expected a DER OID");
      declare
         R : constant Ada.Streams.Stream_Element_Array := Get_Content (Data, Pos, Len);
      begin
         Pos := Pos + Len;
         return R;
      end;
   end Get_OID;

   procedure Skip_TLV (Data : in Ada.Streams.Stream_Element_Array;
                       Pos  : in out Ada.Streams.Stream_Element_Offset) is
      Tag : Tag_Type;
      Len : Ada.Streams.Stream_Element_Offset;
   begin
      Get_Header (Data, Pos, Tag, Len);
      Pos := Pos + Len;
   end Skip_TLV;

   --  ====================== Writer ======================

   function Encode_Length (Len : in Ada.Streams.Stream_Element_Offset)
                           return Ada.Streams.Stream_Element_Array is
   begin
      if Len < 128 then
         return [1 => Tag_Type (Len)];
      end if;
      declare
         V : Interfaces.Unsigned_64 := Interfaces.Unsigned_64 (Len);
         N : Ada.Streams.Stream_Element_Offset := 0;
         B : Ada.Streams.Stream_Element_Array (1 .. 8);
      begin
         while V /= 0 loop
            N := N + 1;
            B (N) := Tag_Type (V and 16#FF#);
            V := Interfaces.Shift_Right (V, 8);
         end loop;
         declare
            R : Ada.Streams.Stream_Element_Array (1 .. N + 1);
         begin
            R (1) := Tag_Type (16#80# or Tag_Type (N));
            for I in 1 .. N loop
               R (I + 1) := B (N - I + 1);
            end loop;
            return R;
         end;
      end;
   end Encode_Length;

   function Encode_TLV (Tag     : in Tag_Type;
                        Content : in Ada.Streams.Stream_Element_Array)
                        return Ada.Streams.Stream_Element_Array is
     ([1 => Tag] & Encode_Length (Content'Length) & Content);

   function Encode_Sequence (Content : in Ada.Streams.Stream_Element_Array)
                              return Ada.Streams.Stream_Element_Array is
     (Encode_TLV (TAG_SEQUENCE, Content));

   function Encode_Integer (Value : in Ada.Streams.Stream_Element_Array)
                             return Ada.Streams.Stream_Element_Array is
      F : Ada.Streams.Stream_Element_Offset := Value'First;
   begin
      if Value'Length = 0 then
         return Encode_TLV (TAG_INTEGER, [1 => 0]);
      end if;
      while F < Value'Last and then Value (F) = 0 loop
         F := F + 1;
      end loop;
      if (Value (F) and 16#80#) /= 0 then
         return Encode_TLV (TAG_INTEGER, [1 => 0] & Value (F .. Value'Last));
      else
         return Encode_TLV (TAG_INTEGER, Value (F .. Value'Last));
      end if;
   end Encode_Integer;

   function Encode_OID (OID : in String) return Ada.Streams.Stream_Element_Array is
      --  Append one arc encoded in base-128 (big-endian) to B.
      procedure Append_Arc (Arc : in Interfaces.Unsigned_64;
                            B   : in out Ada.Streams.Stream_Element_Array;
                            Len : in out Ada.Streams.Stream_Element_Offset);

      --  Append one arc encoded in base-128 (big-endian) to B.
      procedure Append_Arc (Arc : in Interfaces.Unsigned_64;
                            B   : in out Ada.Streams.Stream_Element_Array;
                            Len : in out Ada.Streams.Stream_Element_Offset) is
         V : Interfaces.Unsigned_64 := Arc;
         N : Ada.Streams.Stream_Element_Offset := 0;
         T : Ada.Streams.Stream_Element_Array (1 .. 10);
      begin
         if V = 0 then
            N := 1;
            T (1) := 0;
         else
            while V /= 0 loop
               N := N + 1;
               T (N) := Tag_Type (V and 16#7F#);
               V := Interfaces.Shift_Right (V, 7);
            end loop;
         end if;
         for I in 1 .. N loop
            Len := Len + 1;
            B (Len) := T (N - I + 1) or (if I < N then 16#80# else 0);
         end loop;
      end Append_Arc;

      Content : Ada.Streams.Stream_Element_Array (1 .. 16);
      Len     : Ada.Streams.Stream_Element_Offset := 0;
      First   : Positive := OID'First;
      Next    : Positive;
      A, B    : Interfaces.Unsigned_64;
   begin
      --  Split the dotted-decimal string into arcs.
      Next := OID'First;
      while Next <= OID'Last and then OID (Next) /= '.' loop
         Next := Next + 1;
      end loop;
      if Next > OID'Last then
         raise Encoding_Error with "Invalid OID (missing arc): " & OID;
      end if;
      A := Interfaces.Unsigned_64'Value (OID (OID'First .. Next - 1));

      --  The second arc ends at the next dot.
      First := Next + 1;
      Next := First;
      while Next <= OID'Last and then OID (Next) /= '.' loop
         Next := Next + 1;
      end loop;
      if Next > OID'Last and then First > OID'Last then
         raise Encoding_Error with "Invalid OID (missing second arc): " & OID;
      end if;
      if First > OID'Last then
         raise Encoding_Error with "Invalid OID (missing second arc): " & OID;
      end if;
      if Next > OID'Last then
         B := Interfaces.Unsigned_64'Value (OID (First .. OID'Last));
         Append_Arc (40 * A + B, Content, Len);
         return Encode_TLV (TAG_OID, Content (1 .. Len));
      end if;
      B := Interfaces.Unsigned_64'Value (OID (First .. Next - 1));
      Append_Arc (40 * A + B, Content, Len);

      --  Remaining arcs.
      First := Next + 1;
      while First <= OID'Last loop
         Next := First;
         while Next <= OID'Last and then OID (Next) /= '.' loop
            Next := Next + 1;
         end loop;
         if Next > OID'Last then
            Append_Arc (Interfaces.Unsigned_64'Value (OID (First .. OID'Last)), Content, Len);
            First := OID'Last + 1;
         else
            Append_Arc (Interfaces.Unsigned_64'Value (OID (First .. Next - 1)), Content, Len);
            First := Next + 1;
         end if;
      end loop;
      return Encode_TLV (TAG_OID, Content (1 .. Len));
   exception
      when Constraint_Error =>
         raise Encoding_Error with "Invalid OID: " & OID;
   end Encode_OID;

   function Encode_Octet_String (Content : in Ada.Streams.Stream_Element_Array)
                                return Ada.Streams.Stream_Element_Array is
     (Encode_TLV (TAG_OCTET_STRING, Content));

   function Encode_Bit_String (Content     : in Ada.Streams.Stream_Element_Array;
                                Unused_Bits : in Natural := 0)
                                return Ada.Streams.Stream_Element_Array is
   begin
      if Unused_Bits > 7 then
         raise Encoding_Error with "Invalid BIT STRING: too many unused bits";
      end if;
      return Encode_TLV (TAG_BIT_STRING, [1 => Tag_Type (Unused_Bits)] & Content);
   end Encode_Bit_String;

end Util.Encoders.DER;
