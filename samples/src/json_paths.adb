with Ada.Command_Line;
with Ada.Exceptions;
with Ada.Text_IO;
with Util.Serialize.IO;
with Util.Serialize.IO.JSON;
with Util.Beans.Objects;
with Util.Beans.Objects.Paths;
procedure Json_Paths is

   package UBO renames Util.Beans.Objects;
   package Paths renames Util.Beans.Objects.Paths;

begin
   if Ada.Command_Line.Argument_Count < 1 then
      Ada.Text_IO.Put_Line ("Usage: json_paths file.json [path ...]");
      Ada.Text_IO.Put_Line ("  Extract values from a JSON file by using dot-separated");
      Ada.Text_IO.Put_Line ("  paths, for example: db.host servers.0.name");
      return;
   end if;

   declare
      Root : UBO.Object;
   begin
      Util.Serialize.IO.JSON.Read (Ada.Command_Line.Argument (1), Root);
      for I in 2 .. Ada.Command_Line.Argument_Count loop
         declare
            Path  : constant String := Ada.Command_Line.Argument (I);
            Value : constant UBO.Object := Paths.Get_Value (Root, Path);
         begin
            Ada.Text_IO.Put (Path & " = ");
            if UBO.Is_Null (Value) then
               Ada.Text_IO.Put_Line ("(missing)");
            else
               Ada.Text_IO.Put_Line (Util.Serialize.IO.JSON.To_JSON (Value));
            end if;
         end;
      end loop;
   end;
exception
   when E : Util.Serialize.IO.Parse_Error =>
      Ada.Text_IO.Put_Line ("Error: " & Ada.Exceptions.Exception_Message (E));
      Ada.Command_Line.Set_Exit_Status (Ada.Command_Line.Failure);
end Json_Paths;
