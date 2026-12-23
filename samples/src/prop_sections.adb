-----------------------------------------------------------------------
--  prop_sections -- Property files with sections and typed defaults
--  Copyright (C) 2026 Stephane Carrez
--  Written by Stephane Carrez (Stephane.Carrez@gmail.com)
--  SPDX-License-Identifier: Apache-2.0
-----------------------------------------------------------------------
with Ada.Exceptions;
with Ada.Text_IO;
with Util.Properties;
with Util.Properties.Basic;

--  Example of `Util.Properties`: string properties with a default value,
--  typed properties with `Util.Properties.Basic`, sections checked with
--  `Exists_Manager` and read with `Get (Name) return Manager`, the
--  `NO_PROPERTY` exception message, and iteration over the properties.
procedure Prop_Sections is

   use Util.Properties.Basic;

   procedure Print_Property (Name : in String;
                             Item : in Util.Properties.Value);

   procedure Print_Property (Name : in String;
                             Item : in Util.Properties.Value) is
   begin
      if Util.Properties.Is_Manager (Item) then
         Ada.Text_IO.Put_Line ("  " & Name & " = <section>");
      else
         Ada.Text_IO.Put_Line ("  " & Name & " = "
                               & Util.Properties.To_String (Item));
      end if;
   end Print_Property;

   Props : Util.Properties.Manager;
begin
   --  Build a configuration programmatically.  A property file is loaded
   --  with Props.Load_Properties ("app.properties").
   Props.Set ("app.name", "demo");
   Props.Set ("app.debug", "true");
   declare
      Db : Util.Properties.Manager := Props.Create ("db");
   begin
      Db.Set ("host", "localhost");
      Db.Set ("port", "5432");
   end;

   --  String property with a default value when the name is missing.
   Ada.Text_IO.Put_Line ("app.name  = " & Props.Get ("app.name", "unnamed"));
   Ada.Text_IO.Put_Line ("app.title = " & Props.Get ("app.title", "(none)"));

   --  Typed properties with a default value (Util.Properties.Basic).
   Ada.Text_IO.Put_Line ("app.debug = "
                         & Boolean_Property.Get (Props, "app.debug", False)'Image);

   --  Sections: Exists_Manager tells whether a name is a section.
   Ada.Text_IO.Put_Line ("Exists_Manager (db)    = "
                         & Props.Exists_Manager ("db")'Image);
   Ada.Text_IO.Put_Line ("Exists_Manager (app)   = "
                         & Props.Exists_Manager ("app")'Image);
   Ada.Text_IO.Put_Line ("Exists_Manager (other) = "
                         & Props.Exists_Manager ("other")'Image);
   if Props.Exists_Manager ("db") then
      declare
         Db : constant Util.Properties.Manager := Props.Get ("db");
      begin
         Ada.Text_IO.Put_Line ("db.host = " & Db.Get ("host", "localhost"));
         Ada.Text_IO.Put_Line ("db.port = "
                               & Integer_Property.Get (Db, "port", 5432)'Image);
      end;
   end if;

   --  Getting a missing property raises NO_PROPERTY with the property name.
   begin
      declare
         V : constant String := Props.Get ("missing.key");
         pragma Unreferenced (V);
      begin
         null;
      end;
   exception
      when E : Util.Properties.NO_PROPERTY =>
         Ada.Text_IO.Put_Line ("Get (missing.key) -> "
                               & Ada.Exceptions.Exception_Message (E));
   end;

   --  Iterate over the top level properties.
   Ada.Text_IO.Put_Line ("properties:");
   Props.Iterate (Print_Property'Access);
end Prop_Sections;
