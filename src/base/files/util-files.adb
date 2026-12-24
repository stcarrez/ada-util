-----------------------------------------------------------------------
--  util-files -- Various File Utility Packages
--  Copyright (C) 2001 - 2022 Stephane Carrez
--  Written by Stephane Carrez (Stephane.Carrez@gmail.com)
--  SPDX-License-Identifier: Apache-2.0
-----------------------------------------------------------------------

with System;
with Interfaces.C;
with Interfaces.C.Strings;
with Ada.Directories;
with Ada.IO_Exceptions;
with Ada.Streams;
with Ada.Streams.Stream_IO;
with Ada.Text_IO;
with Util.Strings.Builders;
with Util.Strings.Tokenizers;
with Util.Systems.Os;
with Util.Systems.Types;
package body Util.Files is

   Null_Dir : constant Util.Systems.Os.DIR := Util.Systems.Os.DIR (System.Null_Address);

   function Is_Under (Path : in String; Root : in String) return Boolean;

   --  ------------------------------
   --  Read a complete file into a string.
   --  The <b>Max_Size</b> parameter indicates the maximum size that is read.
   --  ------------------------------
   procedure Read_File (Path     : in String;
                        Into     : in out Unbounded_String;
                        Max_Size : in Natural := 0) is
      use Ada.Streams;
      use Ada.Streams.Stream_IO;

      F      : File_Type;
      Buffer : Stream_Element_Array (1 .. 10_000);
      Pos    : Positive_Count := 1;
      Last   : Stream_Element_Offset;
      Space  : Natural;
   begin
      if Max_Size = 0 then
         Space := Natural'Last;
      else
         Space := Max_Size;
      end if;
      Open (Name => Path, File => F, Mode => In_File);
      loop
         Read (File => F, Item => Buffer, From => Pos, Last => Last);
         if Natural (Last) > Space then
            Last := Stream_Element_Offset (Space);
         end if;
         for I in 1 .. Last loop
            Append (Into, Character'Val (Buffer (I)));
         end loop;
         exit when Last < Buffer'Length;
         Pos := Pos + Positive_Count (Last);
      end loop;
      Close (F);

   exception
      when others =>
         if Is_Open (F) then
            Close (F);
         end if;
         raise;
   end Read_File;

   --  ------------------------------
   --  Read the file with the given path, one line at a time and execute the <b>Process</b>
   --  procedure with each line as argument.
   --  ------------------------------
   procedure Read_File (Path     : in String;
                        Process  : not null access procedure (Line : in String)) is
      File : Ada.Text_IO.File_Type;
   begin
      Ada.Text_IO.Open (File => File,
                        Mode => Ada.Text_IO.In_File,
                        Name => Path);
      while not Ada.Text_IO.End_Of_File (File) loop
         Process (Ada.Text_IO.Get_Line (File));
      end loop;
      Ada.Text_IO.Close (File);
   end Read_File;

   --  ------------------------------
   --  Read the file with the given path, one line at a time and append each line to
   --  the <b>Into</b> vector.
   --  ------------------------------
   procedure Read_File (Path  : in String;
                        Into  : in out Util.Strings.Vectors.Vector) is
      procedure Append (Line : in String);
      procedure Append (Line : in String) is
      begin
         Into.Append (Line);
      end Append;
   begin
      Read_File (Path, Append'Access);
   end Read_File;

   --  ------------------------------
   --  Save the string into a file creating the file if necessary
   --  ------------------------------
   procedure Write_File (Path    : in String;
                         Content : in String) is
      use Ada.Streams;
      use Ada.Streams.Stream_IO;
      use Ada.Directories;

      F : File_Type;
      Buffer : Stream_Element_Array (Stream_Element_Offset (Content'First)
                                     .. Stream_Element_Offset (Content'Last));

      Dir : constant String := Containing_Directory (Path);
   begin
      if not Exists (Dir) then
         Create_Path (Dir);
      end if;
      Create (File => F, Name => Path);
      for I in Content'Range loop
         Buffer (Stream_Element_Offset (I))
           := Stream_Element (Character'Pos (Content (I)));
      end loop;
      Write (F, Buffer);
      Close (F);

   exception
      when others =>
         if Is_Open (F) then
            Close (F);
         end if;
         raise;
   end Write_File;

   --  ------------------------------
   --  Save the string into a file creating the file if necessary
   --  ------------------------------
   procedure Write_File (Path    : in String;
                         Content : in Unbounded_String) is
   begin
      Write_File (Path, Ada.Strings.Unbounded.To_String (Content));
   end Write_File;

   --  ------------------------------
   --  Iterate over the search directories defined in <b>Paths</b> and execute
   --  <b>Process</b> with each directory until it returns <b>True</b> in <b>Done</b>
   --  or the last search directory is found.  Each search directory
   --  is separated by ';' (yes, even on Unix).  When <b>Going</b> is set to Backward, the
   --  directories are searched in reverse order.
   --  ------------------------------
   procedure Iterate_Path (Path     : in String;
                           Process  : not null access procedure (Dir  : in String;
                                                                 Done : out Boolean);
                           Going    : in Direction := Ada.Strings.Forward) is
   begin
      Util.Strings.Tokenizers.Iterate_Tokens (Content => Path,
                                              Pattern => ";",
                                              Process => Process,
                                              Going   => Going);
   end Iterate_Path;

   --  ------------------------------
   --  Find the file `Name` in one of the search directories defined in `Paths`.
   --  Each search directory is separated by ';' by default (yes, even on Unix).
   --  This can be changed by specifying the `Separator` value.
   --  Returns the path to be used for reading the file.
   --  ------------------------------
   function Find_File_Path (Name      : in String;
                            Paths     : in String;
                            Separator : in Character := ';') return String is
      Sep_Pos : Natural;
      Pos     : Positive := Paths'First;
      Last    : constant Natural := Paths'Last;
   begin
      while Pos <= Last loop
         Sep_Pos := Util.Strings.Index (Paths, Separator, Pos);
         if Sep_Pos = 0 then
            Sep_Pos := Last;
         else
            Sep_Pos := Sep_Pos - 1;
         end if;
         declare
            use Ada.Directories;

            Path : constant String := Util.Files.Compose (Paths (Pos .. Sep_Pos), Name);
         begin
            if Exists (Path) and then Kind (Path) = Ordinary_File then
               return Path;
            end if;
         exception
            when Name_Error =>
               null;
         end;
         Pos := Sep_Pos + 2;
      end loop;
      return Name;
   end Find_File_Path;

   --  ------------------------------
   --  Iterate over the search directories defined in <b>Path</b> and search
   --  for files matching the pattern defined by <b>Pattern</b>.  For each file,
   --  execute <b>Process</b> with the file basename and the full file path.
   --  Stop iterating when the <b>Process</b> procedure returns True.
   --  Each search directory is separated by ';'.  When <b>Going</b> is set to Backward, the
   --  directories are searched in reverse order.
   --  ------------------------------
   procedure Iterate_Files_Path (Pattern  : in String;
                                 Path     : in String;
                                 Process  : not null access procedure (Name : in String;
                                                                       File : in String;
                                                                       Done : out Boolean);
                                 Going    : in Direction := Ada.Strings.Forward) is

      procedure Find_Files (Dir  : in String;
                            Done : out Boolean);

      --  ------------------------------
      --  Find the files matching the pattern in <b>Dir</b>.
      --  ------------------------------
      procedure Find_Files (Dir  : in String;
                            Done : out Boolean) is
         use Ada.Directories;

         Filter  : constant Filter_Type := [Ordinary_File => True, others => False];
         Ent     : Directory_Entry_Type;
         Search  : Search_Type;
      begin
         Done := False;
         Start_Search (Search, Directory => Dir,
                       Pattern => Pattern, Filter => Filter);
         while More_Entries (Search) loop
            Get_Next_Entry (Search, Ent);
            declare
               Name      : constant String := Simple_Name (Ent);
               File_Path : constant String := Full_Name (Ent);
            begin
               Process (Name, File_Path, Done);
               exit when Done;
            end;
         end loop;
      end Find_Files;

   begin
      Iterate_Path (Path => Path, Process => Find_Files'Access, Going => Going);
   end Iterate_Files_Path;

   --  ------------------------------
   --  Find the files which match the pattern in the directories specified in the
   --  search path <b>Path</b>.  Each search directory is separated by ';'.
   --  File names are added to the string set in <b>Into</b>.
   --  ------------------------------
   procedure Find_Files_Path (Pattern : in String;
                              Path    : in String;
                              Into    : in out Util.Strings.Maps.Map) is

      procedure Add_File (Name : in String;
                          File_Path : in String;
                          Done : out Boolean);

      --  ------------------------------
      --  Find the files matching the pattern in <b>Dir</b>.
      --  ------------------------------
      procedure Add_File (Name : in String;
                          File_Path : in String;
                          Done      : out Boolean) is
      begin
         if not Into.Contains (Name) then
            Into.Insert (Name, File_Path);
         end if;
         Done := False;
      end Add_File;

   begin
      Iterate_Files_Path (Pattern => Pattern, Path => Path, Process => Add_File'Access);
   end Find_Files_Path;

   --  ------------------------------
   --  Compose an existing path by adding the specified name to each path component
   --  and return a new paths having only existing directories.  Each directory is
   --  separated by ';' (this can be overriding with the `Separator` parameter).
   --  If the composed path exists, it is added to the result path.
   --  Example:
   --    paths = 'web;regtests'  name = 'info'
   --    result = 'web/info;regtests/info'
   --  Returns the composed path.
   --  ------------------------------
   function Compose_Path (Paths     : in String;
                          Name      : in String;
                          Separator : in Character := ';') return String is

      procedure Compose (Dir  : in String;
                         Done : out Boolean);

      Result  : Util.Strings.Builders.Builder (256);

      --  ------------------------------
      --  Build the new path by checking if <b>Name</b> exists in <b>Dir</b>
      --  and appending the new path in the <b>Result</b>.
      --  ------------------------------
      procedure Compose (Dir  : in String;
                         Done : out Boolean) is
         use Ada.Directories;

         Path : constant String := Util.Files.Compose (Dir, Name);
      begin
         Done := False;
         if Exists (Path) and then Kind (Path) = Directory then
            if Util.Strings.Builders.Length (Result) > 0 then
               Util.Strings.Builders.Append (Result, Separator);
            end if;
            Util.Strings.Builders.Append (Result, Path);
         end if;
      exception
         when Name_Error =>
            null;
      end Compose;

   begin
      Iterate_Path (Path => Paths, Process => Compose'Access);
      return Util.Strings.Builders.To_Array (Result);
   end Compose_Path;

   --  ------------------------------
   --  Returns the name of the external file with the specified directory
   --  and the name.  Unlike the Ada.Directories.Compose, the name can represent
   --  a relative path and thus include directory separators.
   --  ------------------------------
   function Compose (Directory : in String;
                     Name      : in String) return String is
   begin
      if Name'Length = 0 then
         return Directory;
      elsif Directory'Length = 0 then
         return Name;
      elsif Directory = "." or else Directory = "./" then
         if Name (Name'First) = '/' then
            return Compose (Directory, Name (Name'First + 1 .. Name'Last));
         else
            return Name;
         end if;
      elsif Directory (Directory'Last) = '/' and then Name (Name'First) = '/' then
         return Directory & Name (Name'First + 1 .. Name'Last);
      elsif Directory (Directory'Last) = '/' or else Name (Name'First) = '/' then
         return Directory & Name;
      else
         return Directory & "/" & Name;
      end if;
   end Compose;

   --  ------------------------------
   --  Both '/' and '\' are treated as directory separators so that a path
   --  using Windows separators cannot bypass the check on Unix systems.
   --  ------------------------------
   function Is_Dir_Separator (C : in Character) return Boolean is
     (C = '/' or else C = '\');

   --  ------------------------------
   --  Returns True if the absolute normalized path `Path` is equal to the
   --  absolute normalized directory `Root` or is contained in it.
   --  ------------------------------
   function Is_Under (Path : in String; Root : in String) return Boolean is
   begin
      if Path'Length < Root'Length then
         return False;
      end if;
      if Path (Path'First .. Path'First + Root'Length - 1) /= Root then
         return False;
      end if;
      if Path'Length = Root'Length then
         return True;
      end if;
      return Root (Root'Last) = '/'
        or else Is_Dir_Separator (Path (Path'First + Root'Length));
   end Is_Under;

   --  ------------------------------
   --  Normalize a path lexically: remove '.' segments and resolve '..' segments
   --  against the preceding segment.  For a relative path, '..' segments that
   --  go above the first segment are kept in the result.
   --  ------------------------------
   function Normalize_Path (Path : in String) return String is
      Segs     : Util.Strings.Vectors.Vector;
      Absolute : constant Boolean := Path'Length > 0
        and then Is_Dir_Separator (Path (Path'First));
      First    : Positive := Path'First;
      Last     : Natural;
      Result   : Unbounded_String;
   begin
      while First <= Path'Last loop
         while First <= Path'Last and then Is_Dir_Separator (Path (First)) loop
            First := First + 1;
         end loop;
         exit when First > Path'Last;
         Last := First;
         while Last <= Path'Last and then not Is_Dir_Separator (Path (Last)) loop
            Last := Last + 1;
         end loop;
         declare
            Seg : constant String := Path (First .. Last - 1);
         begin
            if Seg = "." then
               null;
            elsif Seg = ".." then
               if not Segs.Is_Empty and then Segs.Last_Element /= ".." then
                  Segs.Delete_Last;
               elsif not Absolute then
                  Segs.Append ("..");
               end if;
            else
               Segs.Append (Seg);
            end if;
         end;
         First := Last + 1;
      end loop;
      if Absolute then
         Append (Result, '/');
      end if;
      for Seg of Segs loop
         if Length (Result) > 0 and then Element (Result, Length (Result)) /= '/' then
            Append (Result, '/');
         end if;
         Append (Result, Seg);
      end loop;
      if Length (Result) = 0 then
         return (if Absolute then "/" else ".");
      end if;
      return To_String (Result);
   end Normalize_Path;

   --  ------------------------------
   --  Returns True if the path `Name`, when composed with the directory
   --  `Root`, designates `Root` itself or a path contained in `Root`.
   --  ------------------------------
   function Is_Safe_Path (Root : in String; Name : in String) return Boolean is
      use Ada.Directories;
   begin
      if Name'Length > 0
        and then Util.Strings.Index (Name, ASCII.NUL, Name'First) > 0
      then
         return False;
      end if;
      declare
         Root_Dir : constant String := (if Root'Length = 0 then "." else Root);
         Composed : constant String := Util.Files.Compose (Root_Dir, Name);
         Root_Abs : constant String := Normalize_Path (Full_Name (Root_Dir));
         Full_Abs : constant String := Normalize_Path (Full_Name (Composed));
      begin
         return Is_Under (Full_Abs, Root_Abs);
      end;
   exception
      when Name_Error | Use_Error =>
         return False;
   end Is_Safe_Path;

   --  ------------------------------
   --  Verify that the existing file Path, once canonicalized with
   --  Util.Files.Realpath (symbolic links resolved), is still contained in one
   --  of the search directories Paths.
   --  ------------------------------
   function Is_Safe_Real_Path (Paths : in String;
                               Path  : in String) return Boolean is
      Pos  : Positive := Paths'First;
      Last : constant Natural := Paths'Last;
   begin
      --  Canonicalize the path first (symbolic links are resolved by Realpath).
      --  The computation is in the statement part so that a failure is caught
      --  by the exception handler below.
      declare
         Real_Path : constant String := Util.Files.Realpath (Path);
      begin
         while Pos <= Last loop
            declare
               Sep      : constant Natural := Util.Strings.Index (Paths, ';', Pos);
               Last_Pos : constant Natural := (if Sep = 0 then Last else Sep - 1);
               Dir      : constant String := Paths (Pos .. Last_Pos);
            begin
               if Dir'Length > 0 then
                  declare
                     Real_Dir : constant String := Util.Files.Realpath (Dir);
                  begin
                     if Real_Path = Real_Dir
                       or else
                         (Real_Path'Length > Real_Dir'Length
                          and then Real_Path (Real_Path'First
                                             .. Real_Path'First + Real_Dir'Length - 1) = Real_Dir
                          and then (Real_Dir (Real_Dir'Last) = '/'
                                    or else Real_Path (Real_Path'First + Real_Dir'Length) = '/'))
                     then
                        return True;
                     end if;
                  end;
               end if;
               Pos := Last_Pos + 2;
            end;
         end loop;
         return False;
      end;
   exception
      when Ada.Directories.Name_Error | Ada.Directories.Use_Error =>
         return False;
   end Is_Safe_Real_Path;

   --  ------------------------------
   --  Compose the directory `Root` with the path `Name` but only when the
   --  resulting path is contained in `Root`.  Returns the empty string when
   --  `Name` would escape `Root`.
   --  ------------------------------
   function Compose_Safe_Path (Root : in String; Name : in String) return String is
   begin
      if Is_Safe_Path (Root, Name) then
         return Util.Files.Compose ((if Root'Length = 0 then "." else Root), Name);
      else
         return "";
      end if;
   end Compose_Safe_Path;

   --  ------------------------------
   --  Search the file `Name` in the list of directories `Paths` and return
   --  the full path of the first existing ordinary file whose path is
   --  contained in the search directory.  Returns the empty string when no
   --  such file exists or when `Name` would escape the search directory.
   --  ------------------------------
   function Find_Safe_File_Path (Name      : in String;
                                 Paths     : in String;
                                 Separator : in Character := ';') return String is
      Sep_Pos : Natural;
      Pos     : Positive := Paths'First;
      Last    : constant Natural := Paths'Last;
   begin
      while Pos <= Last loop
         Sep_Pos := Util.Strings.Index (Paths, Separator, Pos);
         if Sep_Pos = 0 then
            Sep_Pos := Last;
         else
            Sep_Pos := Sep_Pos - 1;
         end if;
         declare
            use Ada.Directories;

            Dir  : constant String := Paths (Pos .. Sep_Pos);
            Path : constant String := Compose_Safe_Path (Dir, Name);
         begin
            if Path'Length > 0 and then Exists (Path)
              and then Kind (Path) = Ordinary_File
            then
               return Path;
            end if;
         exception
            when Name_Error | Use_Error =>
               null;
         end;
         Pos := Sep_Pos + 2;
      end loop;
      return "";
   end Find_Safe_File_Path;

   --  ------------------------------
   --  Returns a relative path whose origin is defined by <b>From</b> and which refers
   --  to the absolute path referenced by <b>To</b>.  Both <b>From</b> and <b>To</b> are
   --  assumed to be absolute paths.  Returns the absolute path <b>To</b> if the relative
   --  path could not be found.  Both paths must have at least one root component in common.
   --  ------------------------------
   function Get_Relative_Path (From : in String;
                               To   : in String) return String is
      Result : Unbounded_String;
      Last   : Natural := 0;
   begin
      for I in From'Range loop
         if I > To'Last or else From (I) /= To (I) then
            --  Nothing in common, return the absolute path <b>To</b>.
            if Last <= From'First + 1 then
               return To;
            end if;

            for J in Last .. From'Last - 1 loop
               if From (J) = '/' or else From (J) = '\' then
                  Append (Result, "../");
               end if;
            end loop;
            if Last <= To'Last and then From (I) /= '/' and then From (I) /= '\' then
               Append (Result, "../");
               Append (Result, To (Last .. To'Last));
            end if;
            return To_String (Result);

         elsif I < From'Last and then (From (I) = '/' or else From (I) = '\') then
            Last := I + 1;

         end if;
      end loop;
      if To'Last = From'Last
        or else (To'Last = From'Last + 1
                   and then (To (To'Last) = '/' or else To (To'Last) = '\'))
      then
         return ".";
      elsif Last = 0 then
         return To;
      elsif To (From'Last + 1) = '/' or else To (From'Last + 1) = '\' then
         return To (From'Last + 2 .. To'Last);
      else
         return To (Last .. To'Last);
      end if;
   end Get_Relative_Path;

   --  ------------------------------
   --  Find the position of the end path component in the `Path` starting from the beginning
   --  or from the given position.  The string Path (From .. Path_Component_Position) gives
   --  the path component.
   --  ------------------------------
   function Path_Component_Position (Path : in String;
                                     From : in Natural := 0) return Natural is
      Result : Natural := (if From = 0 then Path'First else From);
   begin
      while Result < Path'Last and then Path (Result) in '/' | '\' loop
         Result := Result + 1;
      end loop;
      loop
         if Result >= Path'Last then
            return Path'Last;
         end if;
         if Path (Result) in '/' | '\' then
            return Result - 1;
         end if;
         Result := Result + 1;
      end loop;
   end Path_Component_Position;

   --  ------------------------------
   --  Rename the old name into a new name.
   --  ------------------------------
   procedure Rename (Old_Name, New_Name : in String) is
      --  Rename a file (the Ada.Directories.Rename does not allow to use the
      --  Unix atomic file rename!)

      C_Old_Path : constant String := Old_Name & ASCII.NUL;
      C_New_Path : constant String := New_Name & ASCII.NUL;
      Result     : Integer;
   begin
      --  Do a system atomic rename of old file in the new file.
      --  Ada.Directories.Rename does not allow this.
      Result := Util.Systems.Os.Sys_Rename (C_Old_Path, C_New_Path);
      if Result /= 0 then
         raise Ada.IO_Exceptions.Use_Error with "Cannot rename file";
      end if;
   end Rename;

   --  ------------------------------
   --  Delete the file including missing symbolic link
   --  or socket files (which GNAT fails to delete,
   --  see gcc/63222 and gcc/56055).
   --  ------------------------------
   function Delete_File (Path : in String) return Integer is
      C_Path : constant String := Path & ASCII.NUL;
   begin
      if Util.Systems.Os.Sys_Unlink (C_Path) = 0 then
         return 0;
      else
         return Util.Systems.Os.Errno;
      end if;
   end Delete_File;

   procedure Delete_File (Path : in String) is
      Result : constant Integer := Delete_File (Path);
   begin
      if Result /= 0 then
         raise Ada.IO_Exceptions.Use_Error with "file """ & Path & """ could not be deleted";
      end if;
   end Delete_File;

   --  ------------------------------
   --  Delete the directory tree recursively.  If the directory tree contains
   --  sockets, special files and dangling symbolic links, they are removed
   --  correctly.  This is a workaround for GNAT bug gcc/63222 and gcc/56055.
   --  ------------------------------
   procedure Delete_Tree (Path : in String) is
      use type System.Address;
      use Util.Systems.Types;
      use Util.Systems.Os;
      use Interfaces.C;

      C_Path         : constant String := Path & ASCII.NUL;
      Dirp           : Util.Systems.Os.DIR;
      Buffer         : String (1 .. 1024);
      Length         : aliased Integer;
      File_Name_Addr : System.Address;
      Result         : Integer;
      St             : aliased Util.Systems.Types.Stat_Type;
   begin
      Dirp := Util.Systems.Os.Opendir (C_Path);
      if Dirp = Null_Dir then
         raise Ada.Directories.Use_Error with "unreadable directory """ & Path & '"';
      end if;

      begin
         loop
            File_Name_Addr := Util.Systems.Os.Readdir (Dirp, Buffer'Address, Length'Access);
            exit when File_Name_Addr = System.Null_Address;
            declare
               subtype File_Name_String is String (1 .. Length);

               File_Name : constant File_Name_String
                 with Import, Address => File_Name_Addr;

            begin
               if File_Name /= "." and then File_Name /= ".." then
                  declare
                     File_Path : constant String
                       := Path & Directory_Separator & File_Name & ASCII.NUL;
                  begin
                     Result := Util.Systems.Os.Sys_Lstat (File_Path, St'Unchecked_Access);
                     if Result = 0 and then (St.st_mode and S_IFMT) = S_IFDIR then
                        Delete_Tree (File_Path (File_Path'First .. File_Path'Last - 1));
                     else
                        Result := Util.Systems.Os.Sys_Unlink (File_Path);
                     end if;
                  end;
               end if;
            end;
         end loop;
         Result := Util.Systems.Os.Closedir (Dirp);

      exception
         when others =>
            Result := Util.Systems.Os.Closedir (Dirp);
            raise;

      end;
      Ada.Directories.Delete_Directory (Path);
   end Delete_Tree;

   --  ------------------------------
   --  Find the canonicalized absolute path of the given file.
   --  ------------------------------
   function Realpath (Path : in String) return String is
      use Interfaces.C.Strings;

      P : chars_ptr := New_String (Path);
      R : chars_ptr;
   begin
      R := Util.Systems.Os.Sys_Realpath (P, Null_Ptr);
      Free (P);
      if R = Null_Ptr then
         raise Ada.Directories.Use_Error with "invalid file """ & Path & '"';
      end if;
      declare
         Result : constant String := Value (R);
      begin
         Free (R);
         return Result;
      end;
   end Realpath;

end Util.Files;
