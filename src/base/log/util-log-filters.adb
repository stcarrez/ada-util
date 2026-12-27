
package body Util.Log.Filters is

   function Apply_Debug (Log  : in Util.Log.Loggers.Logger;
                        Item : in String) return String is
   begin
      return (if Log.Is_Debug_Enabled then Transform (Item) else "");
   end Apply_Debug;

   function Apply_Debug (Log  : in Util.Log.Loggers.Logger;
                        Item : in Ada.Strings.Unbounded.Unbounded_String)
                        return String is
   begin
      return (if Log.Is_Debug_Enabled
              then Transform (Ada.Strings.Unbounded.To_String (Item)) else "");
   end Apply_Debug;

   function Apply_Info (Log  : in Util.Log.Loggers.Logger;
                        Item : in String) return String is
   begin
      return (if Log.Is_Info_Enabled then Transform (Item) else "");
   end Apply_Info;

   function Apply_Info (Log  : in Util.Log.Loggers.Logger;
                        Item : in Ada.Strings.Unbounded.Unbounded_String)
                        return String is
   begin
      return (if Log.Is_Info_Enabled
              then Transform (Ada.Strings.Unbounded.To_String (Item)) else "");
   end Apply_Info;

   function Apply_Warn (Log  : in Util.Log.Loggers.Logger;
                        Item : in String) return String is
   begin
      return (if Log.Is_Warn_Enabled then Transform (Item) else "");
   end Apply_Warn;

   function Apply_Warn (Log  : in Util.Log.Loggers.Logger;
                        Item : in Ada.Strings.Unbounded.Unbounded_String)
                        return String is
   begin
      return (if Log.Is_Warn_Enabled
              then Transform (Ada.Strings.Unbounded.To_String (Item)) else "");
   end Apply_Warn;

   function Apply_Error (Log  : in Util.Log.Loggers.Logger;
                         Item : in String) return String is
   begin
      return (if Log.Is_Error_Enabled then Transform (Item) else "");
   end Apply_Error;

   function Apply_Error (Log  : in Util.Log.Loggers.Logger;
                         Item : in Ada.Strings.Unbounded.Unbounded_String)
                         return String is
   begin
      return (if Log.Is_Error_Enabled
              then Transform (Ada.Strings.Unbounded.To_String (Item)) else "");
   end Apply_Error;

end Util.Log.Filters;
