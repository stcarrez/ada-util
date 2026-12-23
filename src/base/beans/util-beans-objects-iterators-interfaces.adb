-----------------------------------------------------------------------
--  util-beans-objects-iterators-interfaces -- Ada 2012 iterator object
--  Copyright (C) 2026 Stephane Carrez
--  Written by Stephane Carrez (Stephane.Carrez@gmail.com)
--  SPDX-License-Identifier: Apache-2.0
-----------------------------------------------------------------------

package body Util.Beans.Objects.Iterators.Interfaces is

   package body Iter is

      overriding
      function First (Object : in Forward_Iterator) return Iterator is
      begin
         return Object.Iter;
      end First;

      overriding
      function Next (Object : in Forward_Iterator;
                     Pos    : in Iterator) return Iterator is
         pragma Unreferenced (Object);

         Result : Iterator := Pos;
      begin
         Next (Result);
         return Result;
      end Next;

   end Iter;

   function Iterate (Item : in Object) return
     Object_Iterator_Interfaces.Forward_Iterator'Class is
   begin
      return Result : Iter.Forward_Iterator do
         Result.Iter := First (Item);
      end return;
   end Iterate;

end Util.Beans.Objects.Iterators.Interfaces;
