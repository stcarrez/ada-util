-----------------------------------------------------------------------
--  util-blobs -- Binary data content with reference counting
--  Copyright (C) 2022 Stephane Carrez
--  Written by Stephane Carrez (Stephane.Carrez@gmail.com)
--  SPDX-License-Identifier: Apache-2.0
-----------------------------------------------------------------------
with Ada.Streams;
with Util.Refs;
package Util.Blobs with Preelaborate is

   --  ------------------------------
   --  Blob data type
   --  ------------------------------
   --  The **Blob** type is used to represent database blobs.  The data is stored
   --  in an **Ada.Streams.Stream_Element_Array** pointed to by the **Data** member.
   --  The query statement and bind parameter will use a **Blob_Ref** which represents
   --  a reference to the blob data.  This is intended to minimize data copy.
   type Blob (Len : Ada.Streams.Stream_Element_Offset) is new Util.Refs.Ref_Entity with record
      Data : Ada.Streams.Stream_Element_Array (1 .. Len);
   end record;
   type Blob_Access is access all Blob;

   package Blob_References is new Util.Refs.Indefinite_References (Blob, Blob_Access);
   subtype Blob_Ref is Blob_References.Ref;
   subtype Blob_Accessor is Blob_References.Element_Accessor;

   --  Create a blob with an allocated buffer of **Size** bytes.
   function Create_Blob (Size : in Natural) return Blob_Ref;

   --  Create a blob initialized with the given data buffer.
   function Create_Blob (Data : in Ada.Streams.Stream_Element_Array) return Blob_Ref;

   --  Create a blob initialized with the given string.
   function Create_Blob (Content : in String) return Blob_Ref;

   --  Return a null blob.
   function Null_Blob return Blob_Ref;

end Util.Blobs;
