-----------------------------------------------------------------------
--  util-beans-objects-paths -- Dot-path navigation in object trees
--  Copyright (C) 2026 Stephane Carrez
--  Written by Stephane Carrez (Stephane.Carrez@gmail.com)
--  SPDX-License-Identifier: Apache-2.0
-----------------------------------------------------------------------

package body Util.Beans.Objects.Paths is

   function Is_Index (Segment : in String) return Boolean;
   function Step (Current : in Object;
                  Segment : in String) return Object;
   function Navigate (Root : in Object;
                      Path : in String) return Object;

   --  ------------------------------
   --  Returns True if the segment is made only of digits (an array index).
   --  ------------------------------
   function Is_Index (Segment : in String) return Boolean is
   begin
      if Segment'Length = 0 or else Segment'Length > 9 then
         return False;
      end if;
      for I in Segment'Range loop
         if Segment (I) < '0' or else Segment (I) > '9' then
            return False;
         end if;
      end loop;
      return True;
   end Is_Index;

   --  ------------------------------
   --  Navigate one segment from the current object.  A numeric segment on an
   --  array selects the element (0-based), otherwise the segment is a property
   --  name.
   --  ------------------------------
   function Step (Current : in Object;
                  Segment : in String) return Object is
   begin
      if Is_Index (Segment) and then Is_Array (Current) then
         declare
            Index : constant Positive := Positive'Value (Segment) + 1;
         begin
            if Index <= Get_Count (Current) then
               return Util.Beans.Objects.Get_Value (Current, Index);
            else
               return Null_Object;
            end if;
         end;
      end if;
      return Util.Beans.Objects.Get_Value (Current, Segment);
   end Step;

   --  ------------------------------
   --  Navigate the dot-separated path from the root object.
   --  ------------------------------
   function Navigate (Root : in Object;
                      Path : in String) return Object is
      Current : Object := Root;
      Segment : Unbounded_String;
      Escaped : Boolean := False;
   begin
      if Path'Length = 0 then
         return Null_Object;
      end if;
      for I in Path'Range loop
         declare
            C : constant Character := Path (I);
         begin
            if Escaped then
               Append (Segment, C);
               Escaped := False;
            elsif C = '\' then
               Escaped := True;
            elsif C = '.' then
               Current := Step (Current, To_String (Segment));
               Segment := Null_Unbounded_String;
               if Is_Null (Current) then
                  return Null_Object;
               end if;
            else
               Append (Segment, C);
            end if;
         end;
      end loop;
      if Escaped then
         Append (Segment, '\');
      end if;
      return Step (Current, To_String (Segment));
   end Navigate;

   --  ------------------------------
   --  Get the object identified by the dot-separated path.
   --  ------------------------------
   function Get_Value (Root : in Object;
                       Path : in String) return Object is
   begin
      return Navigate (Root, Path);
   end Get_Value;

   --  ------------------------------
   --  Returns True if the path identifies an existing non-null object.
   --  ------------------------------
   function Has_Value (Root : in Object;
                       Path : in String) return Boolean is
   begin
      return not Is_Null (Navigate (Root, Path));
   end Has_Value;

   --  ------------------------------
   --  Get the object identified by the path and convert it to a string.
   --  ------------------------------
   function Get_String (Root    : in Object;
                        Path    : in String;
                        Default : in String) return String is
      Result : constant Object := Navigate (Root, Path);
   begin
      if Is_Null (Result) then
         return Default;
      else
         return To_String (Result);
      end if;
   end Get_String;

   --  ------------------------------
   --  Get the object identified by the path and convert it to an integer.
   --  ------------------------------
   function Get_Integer (Root    : in Object;
                         Path    : in String;
                         Default : in Integer) return Integer is
      Result : constant Object := Navigate (Root, Path);
   begin
      if Is_Null (Result) then
         return Default;
      else
         return To_Integer (Result);
      end if;
   end Get_Integer;

   --  ------------------------------
   --  Get the object identified by the path and convert it to a boolean.
   --  ------------------------------
   function Get_Boolean (Root    : in Object;
                         Path    : in String;
                         Default : in Boolean) return Boolean is
      Result : constant Object := Navigate (Root, Path);
   begin
      if Is_Null (Result) then
         return Default;
      else
         return To_Boolean (Result);
      end if;
   end Get_Boolean;

end Util.Beans.Objects.Paths;
