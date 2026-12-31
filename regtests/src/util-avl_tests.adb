-----------------------------------------------------------------------
--  util-avl-tests -- Unit tests for the Util.AVL generic package
--  Copyright (C) 2026 Stephane Carrez
--  Written by Stephane Carrez (Stephane.Carrez@gmail.com)
--  SPDX-License-Identifier: Apache-2.0
-----------------------------------------------------------------------

with Ada.Calendar;
with Ada.Strings.Unbounded;
with Util.AVL;
with Util.Test_Caller;
package body Util.AVL_Tests is

   use Ada.Strings.Unbounded;
   use Util.Tests;

   package Caller is new Util.Test_Caller (Test, "AVL");

   --  Instantiate the AVL map with unbounded strings as key and element.
   package String_AVL is
     new Util.AVL (Key_Type     => Unbounded_String,
                   Element_Type => Unbounded_String,
                   "<"          => Ada.Strings.Unbounded."<",
                   "="          => Ada.Strings.Unbounded."=");

   procedure Add_Tests (Suite : in Util.Tests.Access_Test_Suite) is
   begin
      Caller.Add_Test (Suite, "Test Util.AVL Insert/Find/Contains",
                       Test_Insert_Find'Access);
      Caller.Add_Test (Suite, "Test Util.AVL iteration",
                       Test_Iteration'Access);
      Caller.Add_Test (Suite, "Test Util.AVL Remove",
                       Test_Remove'Access);
      Caller.Add_Test (Suite, "Test Util.AVL Touch/Expire",
                       Test_Expire'Access);
      Caller.Add_Test (Suite, "Test Util.AVL Clear",
                       Test_Clear'Access);
   end Add_Tests;

   --  ------------------------------
   --  Test the Insert/Find/Contains/Length operations.
   --  ------------------------------
   procedure Test_Insert_Find (T : in out Test) is
      M : String_AVL.Map;
   begin
      T.Assert (String_AVL.Length (M) = 0, "Empty map must have length 0");
      T.Assert (not String_AVL.Has_Element (String_AVL.First (M)),
                "Empty map must have no first element");
      T.Assert (not String_AVL.Has_Element (String_AVL.Last (M)),
                "Empty map must have no last element");

      String_AVL.Insert (M, To_Unbounded_String ("pear"), To_Unbounded_String ("P"));
      String_AVL.Insert (M, To_Unbounded_String ("apple"), To_Unbounded_String ("A"));
      String_AVL.Insert (M, To_Unbounded_String ("orange"), To_Unbounded_String ("O"));
      Assert_Equals (T, 3, String_AVL.Length (M), "Invalid map length");

      T.Assert (String_AVL.Contains (M, To_Unbounded_String ("apple")),
                "Map must contain apple");
      T.Assert (not String_AVL.Contains (M, To_Unbounded_String ("banana")),
                "Map must not contain banana");

      declare
         C : constant String_AVL.Cursor
           := String_AVL.Find (M, To_Unbounded_String ("apple"));
      begin
         T.Assert (String_AVL.Has_Element (C), "Find must locate apple");
         Assert_Equals (T, "A", To_String (String_AVL.Element (C)),
                       "Invalid element for apple");
      end;
      declare
         C : constant String_AVL.Cursor
           := String_AVL.Find (M, To_Unbounded_String ("x"));
      begin
         T.Assert (not String_AVL.Has_Element (C),
                   "Find must not locate a missing key");
      end;

      --  Inserting an existing key replaces the element.
      String_AVL.Insert (M, To_Unbounded_String ("apple"), To_Unbounded_String ("A2"));
      Assert_Equals (T, 3, String_AVL.Length (M),
                     "Re-insert must not change the length");
      Assert_Equals (T, "A2",
                     To_String (String_AVL.Element
                                 (String_AVL.Find (M, To_Unbounded_String ("apple")))),
                     "Re-insert must replace the element");
   end Test_Insert_Find;

   --  ------------------------------
   --  Test the First/Last/Next/Previous iteration in key order.
   --  ------------------------------
   procedure Test_Iteration (T : in out Test) is
      procedure Add (Key : in String);

      M : String_AVL.Map;

      procedure Add (Key : in String) is
      begin
         String_AVL.Insert (M, To_Unbounded_String (Key), To_Unbounded_String (Key));
      end Add;

      procedure Check_Forward (Expected : in String);
      procedure Check_Backward (Expected : in String);

      procedure Check_Forward (Expected : in String) is
         C     : String_AVL.Cursor := String_AVL.First (M);
         Count : Natural := 0;
         Got   : Unbounded_String;
      begin
         while String_AVL.Has_Element (C) loop
            if Count > 0 then
               Append (Got, " ");
            end if;
            Append (Got, String_AVL.Element (C));
            Count := Count + 1;
            String_AVL.Next (C);
         end loop;
         Assert_Equals (T, Expected, To_String (Got), "Invalid forward iteration");
         Assert_Equals (T, String_AVL.Length (M), Count,
                       "Forward iteration must visit all elements");
      end Check_Forward;

      procedure Check_Backward (Expected : in String) is
         C     : String_AVL.Cursor := String_AVL.Last (M);
         Count : Natural := 0;
         Got   : Unbounded_String;
      begin
         while String_AVL.Has_Element (C) loop
            if Count > 0 then
               Append (Got, " ");
            end if;
            Append (Got, String_AVL.Element (C));
            Count := Count + 1;
            String_AVL.Previous (C);
         end loop;
         Assert_Equals (T, Expected, To_String (Got), "Invalid backward iteration");
         Assert_Equals (T, String_AVL.Length (M), Count,
                       "Backward iteration must visit all elements");
      end Check_Backward;
   begin
      --  Insert the key as the element in scrambled order.
      Add ("delta");
      Add ("alpha");
      Add ("echo");
      Add ("bravo");
      Add ("charlie");
      Assert_Equals (T, 5, String_AVL.Length (M), "Invalid map length");

      Check_Forward ("alpha bravo charlie delta echo");
      Check_Backward ("echo delta charlie bravo alpha");

      --  The cursor past the last element has no element.
      declare
         C : String_AVL.Cursor := String_AVL.Last (M);
      begin
         String_AVL.Next (C);
         T.Assert (not String_AVL.Has_Element (C),
                   "Next past the last element must have no element");
      end;
      declare
         C : String_AVL.Cursor := String_AVL.First (M);
      begin
         String_AVL.Previous (C);
         T.Assert (not String_AVL.Has_Element (C),
                   "Previous before the first element must have no element");
      end;
   end Test_Iteration;

   --  ------------------------------
   --  Test the Remove operation.
   --  ------------------------------
   procedure Test_Remove (T : in out Test) is
      procedure Add (Key : in String);

      M : String_AVL.Map;

      procedure Add (Key : in String) is
      begin
         String_AVL.Insert (M, To_Unbounded_String (Key), To_Unbounded_String (Key));
      end Add;
   begin
      Add ("delta");
      Add ("alpha");
      Add ("echo");
      Add ("bravo");
      Add ("charlie");

      --  Removing a missing key is a no-op.
      String_AVL.Remove (M, To_Unbounded_String ("zzz"));
      Assert_Equals (T, 5, String_AVL.Length (M), "Remove of missing key changed length");

      String_AVL.Remove (M, To_Unbounded_String ("charlie"));
      Assert_Equals (T, 4, String_AVL.Length (M), "Invalid map length after remove");
      T.Assert (not String_AVL.Contains (M, To_Unbounded_String ("charlie")),
                "charlie must be removed");
      T.Assert (not String_AVL.Has_Element
                  (String_AVL.Find (M, To_Unbounded_String ("charlie"))),
                "Find must not locate a removed key");

      String_AVL.Remove (M, To_Unbounded_String ("alpha"));
      String_AVL.Remove (M, To_Unbounded_String ("delta"));
      Assert_Equals (T, 2, String_AVL.Length (M), "Invalid map length after removes");

      --  Check the remaining elements in key order.
      declare
         C   : String_AVL.Cursor := String_AVL.First (M);
         Got : Unbounded_String;
      begin
         while String_AVL.Has_Element (C) loop
            if Length (Got) > 0 then
               Append (Got, " ");
            end if;
            Append (Got, String_AVL.Element (C));
            String_AVL.Next (C);
         end loop;
         Assert_Equals (T, "bravo echo", To_String (Got),
                       "Invalid remaining elements");
      end;

      String_AVL.Remove (M, To_Unbounded_String ("bravo"));
      String_AVL.Remove (M, To_Unbounded_String ("echo"));
      Assert_Equals (T, 0, String_AVL.Length (M), "Map must be empty");
      T.Assert (not String_AVL.Has_Element (String_AVL.First (M)),
                "Empty map must have no first element");
   end Test_Remove;

   --  ------------------------------
   --  Test the Touch/Expire expiration queue.
   --  ------------------------------
   procedure Test_Expire (T : in out Test) is
      procedure Add (Key : in String);

      use Ada.Calendar;
      Base : constant Time := Time_Of (2026, 6, 1, 0.0);
      M    : String_AVL.Map;

      procedure Add (Key : in String) is
      begin
         String_AVL.Insert (M, To_Unbounded_String (Key), To_Unbounded_String (Key));
      end Add;
   begin
      Add ("a");
      Add ("b");
      Add ("c");
      Add ("d");

      --  Assign increasing expiration dates (the queue order is a, b, c, d).
      String_AVL.Touch (M, String_AVL.Find (M, To_Unbounded_String ("a")), Base + 10.0);
      String_AVL.Touch (M, String_AVL.Find (M, To_Unbounded_String ("b")), Base + 20.0);
      String_AVL.Touch (M, String_AVL.Find (M, To_Unbounded_String ("c")), Base + 30.0);
      String_AVL.Touch (M, String_AVL.Find (M, To_Unbounded_String ("d")), Base + 40.0);

      --  Expire until Base+25: a and b are removed.
      String_AVL.Expire (M, Base + 25.0);
      Assert_Equals (T, 2, String_AVL.Length (M), "Invalid length after expire");
      T.Assert (not String_AVL.Contains (M, To_Unbounded_String ("a")), "a must expire");
      T.Assert (not String_AVL.Contains (M, To_Unbounded_String ("b")), "b must expire");
      T.Assert (String_AVL.Contains (M, To_Unbounded_String ("c")), "c must remain");
      T.Assert (String_AVL.Contains (M, To_Unbounded_String ("d")), "d must remain");

      --  Touch c with a later date: it is moved at the rear of the queue.
      String_AVL.Touch (M, String_AVL.Find (M, To_Unbounded_String ("c")), Base + 100.0);
      String_AVL.Expire (M, Base + 50.0);
      Assert_Equals (T, 1, String_AVL.Length (M), "Invalid length after second expire");
      T.Assert (String_AVL.Contains (M, To_Unbounded_String ("c")),
                "c must remain after being touched");
      T.Assert (not String_AVL.Contains (M, To_Unbounded_String ("d")), "d must expire");

      --  Touch with an invalid cursor is a no-op.
      String_AVL.Touch (M, String_AVL.Find (M, To_Unbounded_String ("zzz")), Base);
      Assert_Equals (T, 1, String_AVL.Length (M), "Touch of missing key changed length");

      String_AVL.Expire (M, Base + 1000.0);
      Assert_Equals (T, 0, String_AVL.Length (M), "All elements must expire");
   end Test_Expire;

   --  ------------------------------
   --  Test the Clear operation.
   --  ------------------------------
   procedure Test_Clear (T : in out Test) is
      procedure Add (Key : in String);

      use Ada.Calendar;
      Base : constant Time := Time_Of (2026, 6, 1, 0.0);
      M    : String_AVL.Map;

      procedure Add (Key : in String) is
      begin
         String_AVL.Insert (M, To_Unbounded_String (Key), To_Unbounded_String (Key));
      end Add;
   begin
      Add ("delta");
      Add ("alpha");
      Add ("echo");
      Add ("bravo");
      Add ("charlie");
      String_AVL.Touch (M, String_AVL.Find (M, To_Unbounded_String ("alpha")),
                        Base + 10.0);
      Assert_Equals (T, 5, String_AVL.Length (M), "Invalid map length");

      String_AVL.Clear (M);
      Assert_Equals (T, 0, String_AVL.Length (M), "Clear must empty the map");
      T.Assert (not String_AVL.Has_Element (String_AVL.First (M)),
                "Clear must reset the first cursor");
      T.Assert (not String_AVL.Contains (M, To_Unbounded_String ("alpha")),
                "Clear must remove the elements");
      --  The expiration queue is reset: nothing expires.
      String_AVL.Expire (M, Base + 1000.0);
      Assert_Equals (T, 0, String_AVL.Length (M), "Expire on cleared map changed length");

      --  The map is reusable after a Clear.
      Add ("zulu");
      Add ("yankee");
      Assert_Equals (T, 2, String_AVL.Length (M), "Invalid length after re-insert");
      T.Assert (String_AVL.Contains (M, To_Unbounded_String ("zulu")),
                "Map must contain zulu after re-insert");
      declare
         C : String_AVL.Cursor := String_AVL.First (M);
      begin
         Assert_Equals (T, "yankee", To_String (String_AVL.Element (C)),
                       "Invalid first element after re-insert");
         String_AVL.Next (C);
         Assert_Equals (T, "zulu", To_String (String_AVL.Element (C)),
                       "Invalid second element after re-insert");
      end;

      --  Clear on an empty map is a no-op.
      String_AVL.Clear (M);
      String_AVL.Clear (M);
      Assert_Equals (T, 0, String_AVL.Length (M), "Double clear must be a no-op");
   end Test_Clear;

end Util.AVL_Tests;
