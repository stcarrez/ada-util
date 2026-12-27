-----------------------------------------------------------------------
--  util-log-filters -- Log formatter
--  Copyright (C) 2026 Stephane Carrez
--  Written by Stephane Carrez (Stephane.Carrez@gmail.com)
--  SPDX-License-Identifier: Apache-2.0
-----------------------------------------------------------------------
with Ada.Strings.Unbounded;
with Util.Log.Loggers;

--  == Log Filters ==
--  The `Util.Log.Filters` generic package can be used to apply filters on
--  log parameters.  The package must be instantiated with a `Transform`
--  function that applies some transformation on a string log parameter.
--  The package defines several `Apply_Debug`, `Apply_Info`, `Apply_Warn`
--  and `Apply_Error` function that will execute the `Transform` function
--  with the item if the corresponding log level is enabled.  If the
--  log level is not enabled, the function returns an empty string.
--
--  The first example masks a secret with 'X' characters, keeping only
--  the length of the value visible:
--
--    function Mask (Value : in String) return String is
--       Result : String (1 .. Value'Length);
--    begin
--       for I in Result'Range loop
--          Result (I) := 'X';
--       end loop;
--       return Result;
--    end Mask;
--
--    package Mask_Filters is new Util.Log.Filters (Transform => Mask);
--
--    Log.Info ("User {0} logged in", Mask_Filters.Apply_Info (Log, Password));
--
--  The second example decorates the log parameter with an ANSI color
--  (red, `ESC [ 31 m`) followed by the reset sequence (`ESC [ 0 m`):
--
--    function Red (Value : in String) return String is
--    begin
--       return ASCII.ESC & "[31m" & Value & ASCII.ESC & "[0m";
--    end Red;
--
--    package Red_Filters is new Util.Log.Filters (Transform => Red);
--
--    Log.Error ("Cannot connect to {0}", Red_Filters.Apply_Error (Log, Host));
generic
   with function Transform (Value : in String) return String;
package Util.Log.Filters is

   function Apply_Debug (Log  : in Util.Log.Loggers.Logger;
                         Item : in String)
                         return String with Inline_Always;
   function Apply_Debug (Log  : in Util.Log.Loggers.Logger;
                         Item : in Ada.Strings.Unbounded.Unbounded_String)
                         return String with Inline_Always;

   function Apply_Info (Log  : in Util.Log.Loggers.Logger;
                        Item : in String)
                        return String with Inline_Always;
   function Apply_Info (Log  : in Util.Log.Loggers.Logger;
                        Item : in Ada.Strings.Unbounded.Unbounded_String)
                        return String with Inline_Always;

   function Apply_Warn (Log  : in Util.Log.Loggers.Logger;
                        Item : in String)
                        return String with Inline_Always;
   function Apply_Warn (Log  : in Util.Log.Loggers.Logger;
                        Item : in Ada.Strings.Unbounded.Unbounded_String)
                        return String with Inline_Always;

   function Apply_Error (Log  : in Util.Log.Loggers.Logger;
                         Item : in String)
                         return String with Inline_Always;
   function Apply_Error (Log  : in Util.Log.Loggers.Logger;
                         Item : in Ada.Strings.Unbounded.Unbounded_String)
                         return String with Inline_Always;

end Util.Log.Filters;
