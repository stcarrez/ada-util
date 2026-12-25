-----------------------------------------------------------------------
--  util-http-clients-sc -- HTTP Clients with Simple Components
--  Copyright (C) 2026 Stephane Carrez
--  Written by Stephane Carrez (Stephane.Carrez@gmail.com)
--  SPDX-License-Identifier: Apache-2.0
-----------------------------------------------------------------------

with Ada.Characters.Handling;
with Ada.Exceptions;
with Ada.Strings.Fixed;
with Ada.Strings.Unbounded;
with Ada.Unchecked_Deallocation;
with GNAT.Sockets.Connection_State_Machine.HTTP_Server;
with GNAT.Sockets.Connection_State_Machine.HTTP_Client;
with Util.Log.Loggers;
package body Util.Http.Clients.SC is

   use Ada.Strings.Unbounded;
   use type Ada.Exceptions.Exception_Id;

   package SC_HTTP renames GNAT.Sockets.Connection_State_Machine.HTTP_Client;
   package HTTP_Server renames GNAT.Sockets.Connection_State_Machine.HTTP_Server;

   Log : constant Util.Log.Loggers.Logger := Util.Log.Loggers.Create ("Util.Http.Clients.SC");

   Manager : aliased SC_Http_Manager;

   type Method_Type is (GET_METHOD, HEAD_METHOD, POST_METHOD,
                        PUT_METHOD, DELETE_METHOD, OPTIONS_METHOD);

   type Scheme_Type is (HTTP_SCHEME, HTTPS_SCHEME);

   function Equal_Ignore_Case (Left, Right : in String) return Boolean;

   function Equal_Ignore_Case (Left, Right : in String) return Boolean is
   begin
      if Left'Length /= Right'Length then
         return False;
      end if;
      for I in Left'Range loop
         if Ada.Characters.Handling.To_Lower (Left (I))
           /= Ada.Characters.Handling.To_Lower (Right (I + (Right'First - Left'First)))
         then
            return False;
         end if;
      end loop;
      return True;
   end Equal_Ignore_Case;

   --  Destination that accumulates the response body in memory.
   type Body_Destination is new HTTP_Server.Content_Destination with record
      Buffer : Unbounded_String;
   end record;

   procedure Put (Dest : in out Body_Destination;
                  Data : in String);

   overriding
   procedure Put (Dest : in out Body_Destination;
                  Data : in String) is
   begin
      Append (Dest.Buffer, Data);
   end Put;

   --  ------------------------------
   --  Split the URI into the scheme, host, port and path components.
   --  ------------------------------
   procedure Parse_URI (URI    : in String;
                        Scheme : out Scheme_Type;
                        Host   : out Unbounded_String;
                        Port   : out GNAT.Sockets.Port_Type;
                        Path   : out Unbounded_String);

   procedure Parse_URI (URI    : in String;
                        Scheme : out Scheme_Type;
                        Host   : out Unbounded_String;
                        Port   : out GNAT.Sockets.Port_Type;
                        Path   : out Unbounded_String) is
      use Ada.Strings.Fixed;

      Sep : constant Natural := Index (URI, "://");
   begin
      if Sep > 0 then
         if Equal_Ignore_Case (URI (URI'First .. Sep - 1), "http") then
            Scheme := HTTP_SCHEME;
         elsif Equal_Ignore_Case (URI (URI'First .. Sep - 1), "https") then
            Scheme := HTTPS_SCHEME;
         else
            raise Connection_Error
              with "Unsupported scheme in URI " & URI & ": only http and https are supported";
         end if;
      else
         Scheme := HTTP_SCHEME;
      end if;
      declare
         Rest  : constant String
           := (if Sep > 0 then URI (Sep + 3 .. URI'Last) else URI);
         Slash : constant Natural := Index (Rest, "/");
         Auth  : constant String
           := (if Slash > 0 then Rest (Rest'First .. Slash - 1) else Rest);
         Colon : constant Natural := Index (Auth, ":");
      begin
         if Colon > 0 then
            Host := To_Unbounded_String (Auth (Auth'First .. Colon - 1));
            Port := GNAT.Sockets.Port_Type'Value (Auth (Colon + 1 .. Auth'Last));
         else
            Host := To_Unbounded_String (Auth);
            if Scheme = HTTPS_SCHEME then
               Port := GNAT.Sockets.Port_Type (443);
            else
               Port := GNAT.Sockets.Port_Type (80);
            end if;
         end if;
         if Slash > 0 then
            Path := To_Unbounded_String (Rest (Slash .. Rest'Last));
         else
            Path := To_Unbounded_String ("/");
         end if;
      end;
   end Parse_URI;

   --  ------------------------------
   --  Register the Simple Components Http manager.
   --  ------------------------------
   procedure Register is
   begin
      Default_Http_Manager := Manager'Access;
   end Register;

   --  ------------------------------
   --  No listening socket is used for the client, this is never called.
   --  ------------------------------
   overriding
   function Create (Factory  : access SC_TLS_Factory;
                    Listener : access Server.Connections_Server'Class;
                    From     : GNAT.Sockets.Sock_Addr_Type)
                    return Server.Connection_Ptr is
      pragma Unreferenced (Factory, Listener, From);
   begin
      return null;
   end Create;

   --  ------------------------------
   --  Create a connection set: a connection server with its factory and the
   --  HTTP session retained by a handle.
   --  ------------------------------
   procedure Create_Connection (Conn : in out SC_Connection);

   procedure Create_Connection (Conn : in out SC_Connection) is
   begin
      Conn.Srv     := new Server.Connections_Server (Factory => Conn.Factory,
                                                      Port    => GNAT.Sockets.No_Port);
      Conn.Session := new Signaled.HTTP_Session_Signaled
        (Listener        => Conn.Srv,
         Response_Length => 8192,
         Input_Size      => 65536,
         Output_Size     => 65536);
      --  Retain the session so that the connection server does not destroy it
      --  when the connection is down.
      Server.Handles.Set (Conn.Handle, Conn.Session.all'Unchecked_Access);
   end Create_Connection;

   --  ------------------------------
   --  Create a new HTTP request associated with the current request manager.
   --  ------------------------------
   overriding
   procedure Create (Manager  : in SC_Http_Manager;
                     Http     : in out Client'Class) is
      pragma Unreferenced (Manager);

      Req : constant SC_Http_Request_Access := new SC_Http_Request;
   begin
      Req.Http.Factory := new Server.Connections_Factory;
      Create_Connection (Req.Http);

      Req.Tls.Factory := new SC_TLS_Factory (Decoded_Size => 65536);
      --  Load the CA certificates from the default OpenSSL verify paths
      --  (SSL_CERT_DIR, SSL_CERT_FILE or the default OpenSSL locations).
      declare
         TLS : SC_TLS_Factory renames SC_TLS_Factory (Req.Tls.Factory.all);
      begin
         TLS.Set_Default_Verify_Paths (SC_OpenSSL.Client_Context);
      end;
      Create_Connection (Req.Tls);
      Http.Delegate := Req.all'Access;
   end Create;

   --  ------------------------------
   --  Execute an HTTP request on the given URI and collect the response.
   --  ------------------------------
   procedure Do_Request (Manager  : in SC_Http_Manager;
                         Http     : in Client'Class;
                         Method   : in Method_Type;
                         URI      : in String;
                         Data     : in String;
                         Has_Data : in Boolean;
                         Reply    : out Response'Class);

   procedure Do_Request (Manager  : in SC_Http_Manager;
                         Http     : in Client'Class;
                         Method   : in Method_Type;
                         URI      : in String;
                         Data     : in String;
                         Has_Data : in Boolean;
                         Reply    : out Response'Class) is
      pragma Unreferenced (Manager);

      Req     : constant SC_Http_Request_Access
        := SC_Http_Request'Class (Http.Delegate.all)'Access;

      Scheme  : Scheme_Type;
      Host    : Unbounded_String;
      Path    : Unbounded_String;
      Port    : GNAT.Sockets.Port_Type;
      MIME    : Unbounded_String;

      Session : SC_Session_Access;

      --  Set a request header on the HTTP session.  Only the headers known to
      --  the Simple Components library can be sent.
      procedure Set_Session_Header (Name  : in String;
                                    Value : in String);

      procedure Set_Session_Header (Name  : in String;
                                    Value : in String) is
         Header_Value : constant HTTP_Server.Header_Value := HTTP_Server.Value (Name);
      begin
         if Has_Data and then Equal_Ignore_Case (Name, "Content-Type") then
            null;  --  The Content-Type header is passed with the MIME parameter.
         elsif not Header_Value.None
           and then Header_Value.Header in HTTP_Server.Text_Header
         then
            Session.all.Set_Request_Header (Header_Value.Header, Value);
         else
            Log.Debug ("Header {0} is not supported by Simple Components and is ignored", Name);
         end if;
      end Set_Session_Header;

   begin
      Parse_URI (URI, Scheme, Host, Port, Path);
      if Scheme = HTTPS_SCHEME then
         Session := Req.Tls.Session;
      else
         Session := Req.Http.Session;
      end if;
      if Has_Data and then Req.Contains_Header ("Content-Type") then
         MIME := To_Unbounded_String (Req.Get_Header ("Content-Type"));
      end if;

      Signaled.Connect (Session.all, To_String (Host), Port, Timeout => Req.Timeout);
      Req.Iterate_Headers (Set_Session_Header'Access);

      declare
         Dest : aliased Body_Destination;
         Rep  : SC_Http_Response_Access;
      begin
         case Method is
            when GET_METHOD =>
               Session.all.Get (To_String (Path), Dest'Unchecked_Access);

            when HEAD_METHOD =>
               Session.all.Head (To_String (Path));

            when POST_METHOD =>
               Session.all.Post (To_String (Path), Data, Dest'Unchecked_Access,
                                 MIME => (if Length (MIME) > 0
                                          then To_String (MIME) else SC_HTTP.Post_MIME));

            when PUT_METHOD =>
               Session.all.Put (To_String (Path), Data, Dest'Unchecked_Access,
                                MIME => (if Length (MIME) > 0
                                         then To_String (MIME) else SC_HTTP.Put_MIME));

            when DELETE_METHOD =>
               Session.all.Delete (To_String (Path), Dest'Unchecked_Access);

            when OPTIONS_METHOD =>
               Session.all.Options (To_String (Path), Dest'Unchecked_Access);
         end case;

         --  Wait for the end of the query.
         Signaled.Wait (Session.all, False, Req.Timeout);

         --  Report a connection error saved by the connection object.
         declare
            Error : Ada.Exceptions.Exception_Occurrence;
         begin
            Session.all.Get_Occurrence (Error);
            if Ada.Exceptions.Exception_Identity (Error) /= Ada.Exceptions.Null_Id then
               raise Connection_Error
                 with Ada.Exceptions.Exception_Information (Error);
            end if;
         end;

         Rep := new SC_Http_Response;
         Rep.Set_Status (Session.all.Get_Response_Code);
         for H in SC_HTTP.Text_Header'Range loop
            declare
               Value : constant String := Session.all.Get_Response_Header (H);
            begin
               if Value'Length > 0 then
                  Rep.Add_Header (SC_HTTP.Image (H), Value);
               end if;
            end;
         end loop;
         Rep.Set_Body (To_String (Dest.Buffer));
         Reply.Delegate := Rep.all'Access;
      end;

   exception
      when Connection_Error =>
         raise;
      when Error : others =>
         Log.Error ("HTTP request on {0} failed: {1}",
                    URI, Ada.Exceptions.Exception_Information (Error));
         raise Connection_Error with Ada.Exceptions.Exception_Information (Error);
   end Do_Request;

   overriding
   procedure Do_Get (Manager  : in SC_Http_Manager;
                     Http     : in Client'Class;
                     URI      : in String;
                     Reply    : out Response'Class) is
   begin
      Log.Info ("GET {0}", URI);
      Do_Request (Manager, Http, GET_METHOD, URI, "", False, Reply);
   end Do_Get;

   overriding
   procedure Do_Head (Manager  : in SC_Http_Manager;
                      Http     : in Client'Class;
                      URI      : in String;
                      Reply    : out Response'Class) is
   begin
      Log.Info ("HEAD {0}", URI);
      Do_Request (Manager, Http, HEAD_METHOD, URI, "", False, Reply);
   end Do_Head;

   overriding
   procedure Do_Post (Manager  : in SC_Http_Manager;
                      Http     : in Client'Class;
                      URI      : in String;
                      Data     : in String;
                      Reply    : out Response'Class) is
   begin
      Log.Info ("POST {0}", URI);
      Do_Request (Manager, Http, POST_METHOD, URI, Data, True, Reply);
   end Do_Post;

   overriding
   procedure Do_Put (Manager  : in SC_Http_Manager;
                     Http     : in Client'Class;
                     URI      : in String;
                     Data     : in String;
                     Reply    : out Response'Class) is
   begin
      Log.Info ("PUT {0}", URI);
      Do_Request (Manager, Http, PUT_METHOD, URI, Data, True, Reply);
   end Do_Put;

   overriding
   procedure Do_Patch (Manager  : in SC_Http_Manager;
                       Http     : in Client'Class;
                       URI      : in String;
                       Data     : in String;
                       Reply    : out Response'Class) is
      pragma Unreferenced (Manager, Http, URI, Data, Reply);
   begin
      raise Connection_Error
        with "PATCH method is not supported by the Simple Components HTTP client";
   end Do_Patch;

   overriding
   procedure Do_Delete (Manager  : in SC_Http_Manager;
                        Http     : in Client'Class;
                        URI      : in String;
                        Reply    : out Response'Class) is
   begin
      Log.Info ("DELETE {0}", URI);
      Do_Request (Manager, Http, DELETE_METHOD, URI, "", False, Reply);
   end Do_Delete;

   overriding
   procedure Do_Options (Manager  : in SC_Http_Manager;
                         Http     : in Client'Class;
                         URI      : in String;
                         Reply    : out Response'Class) is
   begin
      Log.Info ("OPTIONS {0}", URI);
      Do_Request (Manager, Http, OPTIONS_METHOD, URI, "", False, Reply);
   end Do_Options;

   --  ------------------------------
   --  Set the timeout for the connection.
   --  ------------------------------
   overriding
   procedure Set_Timeout (Manager : in SC_Http_Manager;
                          Http    : in Client'Class;
                          Timeout : in Duration) is
      pragma Unreferenced (Manager);

      Req : constant SC_Http_Request_Access
        := SC_Http_Request'Class (Http.Delegate.all)'Access;
   begin
      Req.Timeout := Timeout;
   end Set_Timeout;

   --  ------------------------------
   --  Shutdown and release a connection set.
   --  ------------------------------
   procedure Finalize_Connection (Conn : in out SC_Connection);

   procedure Finalize_Connection (Conn : in out SC_Connection) is
   begin
      if Conn.Session /= null then
         Conn.Session.all.Shutdown;
         for I in 1 .. 100 loop
            exit when Conn.Session.all.Is_Down;
            delay 0.01;
         end loop;
         delay 0.05;
         --  Release the session.  The handle owns it, it is not freed directly.
         Server.Handles.Invalidate (Conn.Handle);
         Conn.Session := null;
      end if;
   end Finalize_Connection;

   overriding
   procedure Finalize (Request : in out SC_Http_Request) is
      procedure Free_Server is new Ada.Unchecked_Deallocation
        (Object => Server.Connections_Server'Class,
         Name   => Server.Connections_Server_Ptr);
      procedure Free_Factory is new Ada.Unchecked_Deallocation
        (Object => Server.Connections_Factory'Class,
         Name   => SC_Factory_Access);
   begin
      Finalize_Connection (Request.Http);
      Finalize_Connection (Request.Tls);
      Free_Server (Request.Http.Srv);
      Free_Server (Request.Tls.Srv);
      Free_Factory (Request.Http.Factory);
      Free_Factory (Request.Tls.Factory);
   end Finalize;

end Util.Http.Clients.SC;
