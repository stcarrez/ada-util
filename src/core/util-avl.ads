-----------------------------------------------------------------------
--  util-avl -- Simple AVL tree with expiration management
--  Copyright (C) 2026 Stephane Carrez
--  Written by Stephane Carrez (Stephane.Carrez@gmail.com)
--  SPDX-License-Identifier: Apache-2.0
-----------------------------------------------------------------------

with Ada.Finalization;
with Ada.Calendar;

--  == AVL container ==
--  The `Util.AVL` generic package implements a classical AVL tree with
--  an expiration queue.  This is intentionally a minimal map with an
--  expiration queue.  For a full container API (bulk operations,
--  map-wide iteration callbacks, …) use `Ada.Containers`.  When elements
--  are added in the AVL tree, they are also associated with an access date
--  and appended to a doubly linked list.  The `Touch` procedure can later
--  be used to update the access date and move the item at the rear of the
--  expiration queue.  The `Expire` procedure walks the expiration queue
--  and removes the elements that are older than a given expiration date.
--  This combinaison allows to have an efficient management of expiration
--  without having to scan the complete tree.  The `Clear` procedure removes
--  all the elements and is also called by `Finalize`.
--
--  The following example manages HTTP sessions in an AVL map keyed by the
--  session identifier.  The `Session` record holds the session data
--  (user name, login date, …) and the map is instantiated with
--  `Unbounded_String` keys and `Session` elements (the `<` and `=`
--  comparators come from `Ada.Strings.Unbounded`):
--
--    package Session_Map is
--      new Util.AVL (Key_Type     => Ada.Strings.Unbounded.Unbounded_String,
--                    Element_Type => Session);
--
--    Sessions : Session_Map.Map;
--
--  A new session is created with `Insert`; the session is added at the rear
--  of the expiration queue:
--
--    Session_Map.Insert (Sessions, To_Unbounded_String (Session_Id), New_Session);
--
--  Each time the session is used, `Touch` updates its expiration date to
--  now + the session timeout and moves it at the rear of the expiration
--  queue:
--
--    Session_Map.Touch (Sessions, Session_Map.Find (Sessions, Session_Id),
--                       Ada.Calendar.Clock + SESSION_TIMEOUT);
--
--  A periodic task calls `Expire` to remove the sessions that have not been
--  used during the last `SESSION_TIMEOUT` seconds (their expiration date is
--  older than now):
--
--    Session_Map.Expire (Sessions, Ada.Calendar.Clock);
generic
   type Key_Type is private;
   type Element_Type is private;
   with function "<" (Left, Right : Key_Type) return Boolean is <>;
   with function "=" (Left, Right : Key_Type) return Boolean is <>;
package Util.AVL is

   type Map is tagged limited private;
   type Cursor is limited private;

   --  Insert in the AVL container the element associated with the key.
   --  The element is added at the rear of the expiration queue.
   procedure Insert (Container : in out Map;
                     Key : in Key_Type;
                     Element : in Element_Type);

   --  Remove from the AVL container the element with the given key.
   procedure Remove (Container : in out Map;
                     Key : in Key_Type);

   --  Remove all the elements from the container.
   procedure Clear (Container : in out Map);

   --  Find the position of the element in the container.
   function Find (Container : in Map; Key : in Key_Type) return Cursor;

   --  Returns the number of elements in the container.
   function Length (Container : in Map) return Natural;

   --  Returns true if the container has an element with the given key.
   function Contains (Container : in Map; Key : in Key_Type) return Boolean;

   --  Returns a cursor to the first element (smallest key).
   function First (Container : in Map) return Cursor;

   --  Returns a cursor to the last element (greatest key).
   function Last (Container : in Map) return Cursor;

   --  Returns true if the cursor holds an element.
   function Has_Element (Position : in Cursor) return Boolean;

   --  Returns the element pointed to by the cursor.
   function Element (Position : in Cursor) return Element_Type;

   --  Move the cursor to the next element in key order.
   procedure Next (Position : in out Cursor);

   --  Move the cursor to the previous element in key order.
   procedure Previous (Position : in out Cursor);

   --  Touch the element pointed to by the cursor in the map.
   --  The element is moved at rear of the expiration queue.
   procedure Touch (Container : in out Map;
                    Position  : in Cursor;
                    Date      : in Ada.Calendar.Time);

   --  Expire and remove the elements from the front of the expiration
   --  queue until the given date.
   procedure Expire (Container : in out Map;
                     Date      : in Ada.Calendar.Time);

private
   type Balance_Type is range -2 .. +2;

   type Node_Type;
   type Node_Access is access all Node_Type;
   type Node_Type is limited record
      Parent      : Node_Access;
      Left        : Node_Access;
      Right       : Node_Access;
      Next_Expire : Node_Access;
      Prev_Expire : Node_Access;
      Timestamp   : Ada.Calendar.Time;
      Key         : Key_Type;
      Element     : Element_Type;
      Balance     : Balance_Type := 0;
   end record;

   type Map is new Ada.Finalization.Limited_Controlled with record
      Root         : Node_Access;
      First_Expire : Node_Access;
      Last_Expire  : Node_Access;
      Count        : Natural := 0;
   end record;

   --  Remove all the elements when the map is finalized.
   overriding
   procedure Finalize (Container : in out Map);

   type Cursor is limited record
      Pos : Node_Access;
   end record;

end Util.AVL;
