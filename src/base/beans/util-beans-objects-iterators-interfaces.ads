-----------------------------------------------------------------------
--  util-beans-objects-iterators-interfaces -- Ada 2012 iterator object
--  Copyright (C) 2026 Stephane Carrez
--  Written by Stephane Carrez (Stephane.Carrez@gmail.com)
--  SPDX-License-Identifier: Apache-2.0
-----------------------------------------------------------------------
with Ada.Iterator_Interfaces;

--  == Object iterator interfaces ==
--  This child package provides the Ada 2012 style iterator object for the
--  `Util.Beans.Objects.Iterators.Iterator` type: the `Iterate` function
--  returns an iterator object that can be used in a `for ... of` loop:
--
--    with Util.Beans.Objects.Iterators.Interfaces;
--    ...
--       for Item of Util.Beans.Objects.Iterators.Interfaces.Iterate (Object) loop
--          ...  --  Item : Object
--       end loop;
--
--  Since Ada 2022, the `Util.Beans.Objects.Iterators.Iterator` type also
--  supports the `Iterable` aspect and can be used directly in a `for` loop
--  (see `Util.Beans.Objects.Iterators`).
package Util.Beans.Objects.Iterators.Interfaces is

   package Object_Iterator_Interfaces is
      new Ada.Iterator_Interfaces (Iterator, Has_Element);

   function Iterate (Item : in Object) return
            Object_Iterator_Interfaces.Forward_Iterator'Class;

private

   package Iter is

      type Forward_Iterator is limited new
        Object_Iterator_Interfaces.Forward_Iterator with record
         Iter : Iterator;
      end record;

      overriding
      function First (Object : in Forward_Iterator) return Iterator;

      overriding
      function Next (Object : in Forward_Iterator;
                     Pos    : in Iterator) return Iterator;

   end Iter;

end Util.Beans.Objects.Iterators.Interfaces;
