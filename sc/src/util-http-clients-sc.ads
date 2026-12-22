-----------------------------------------------------------------------
--  util-http-clients-sc -- HTTP Clients with Simple Components
--  Copyright (C) 2026 Stephane Carrez
--  Written by Stephane Carrez (Stephane.Carrez@gmail.com)
--  SPDX-License-Identifier: Apache-2.0
-----------------------------------------------------------------------

--  == HTTP client with Simple Components ==
--  The `Util.Http.Clients.SC` package provides an HTTP client backend for the
--  `Util.Http.Clients` package on top of the Simple Components library
--  (`GNAT.Sockets.Connection_State_Machine.HTTP_Client`).
--
--  To use it, register the SC HTTP manager before creating a client and
--  execute the HTTP requests as usual:
--
--    Util.Http.Clients.SC.Register;
--    declare
--       Http     : Util.Http.Clients.Client;
--       Response : Util.Http.Clients.Response;
--    begin
--       Http.Get ("https://www.google.com", Response);
--       ...
--    end;
--
--  The supported HTTP methods are GET, HEAD, POST, PUT, DELETE and OPTIONS.
--  The PATCH method is not provided by the Simple Components HTTP client and
--  the `Util.Http.Clients.Patch` operation raises the `Connection_Error`
--  exception.
--
--  Both the `http` and `https` schemes are supported.  HTTPS uses the OpenSSL
--  support of Simple Components (`GNAT.Sockets.Server.OpenSSL`): the CA
--  certificates are loaded from the default OpenSSL verify paths with
--  `Set_Default_Verify_Paths` (the `SSL_CERT_DIR` and `SSL_CERT_FILE`
--  environment variables can be used to override them).
--
--  Request headers are transferred to the Simple Components HTTP session with
--  `Set_Request_Header`.  Only the headers known to the Simple Components
--  library can be sent, other headers are ignored.  For the POST and PUT
--  methods, the `Content-Type` request header is used as the MIME type of the
--  request content.  Note that the DELETE and OPTIONS methods of the Simple
--  Components HTTP client do not send the `Content-Type` header.
--
with GNAT.Sockets;
with GNAT.Sockets.Server;
with Util.Http.Mockups;
private with GNAT.Sockets.Server.Handles;
private with GNAT.Sockets.Server.OpenSSL;
private with GNAT.Sockets.Connection_State_Machine.HTTP_Client.Signaled;
package Util.Http.Clients.SC is

   --  Register the Simple Components Http manager.
   procedure Register;

private

   package Server renames GNAT.Sockets.Server;
   package SC_OpenSSL renames GNAT.Sockets.Server.OpenSSL;
   package Signaled renames GNAT.Sockets.Connection_State_Machine.HTTP_Client.Signaled;

   type SC_Http_Manager is new Http_Manager with null record;
   type SC_Http_Manager_Access is access all Http_Manager'Class;

   --  Create a new HTTP request associated with the current request manager.
   overriding
   procedure Create (Manager  : in SC_Http_Manager;
                     Http     : in out Client'Class);

   overriding
   procedure Do_Get (Manager  : in SC_Http_Manager;
                     Http     : in Client'Class;
                     URI      : in String;
                     Reply    : out Response'Class);

   overriding
   procedure Do_Head (Manager  : in SC_Http_Manager;
                      Http     : in Client'Class;
                      URI      : in String;
                      Reply    : out Response'Class);

   overriding
   procedure Do_Post (Manager  : in SC_Http_Manager;
                      Http     : in Client'Class;
                      URI      : in String;
                      Data     : in String;
                      Reply    : out Response'Class);

   overriding
   procedure Do_Put (Manager  : in SC_Http_Manager;
                     Http     : in Client'Class;
                     URI      : in String;
                     Data     : in String;
                     Reply    : out Response'Class);

   overriding
   procedure Do_Patch (Manager  : in SC_Http_Manager;
                       Http     : in Client'Class;
                       URI      : in String;
                       Data     : in String;
                       Reply    : out Response'Class);

   overriding
   procedure Do_Delete (Manager  : in SC_Http_Manager;
                        Http     : in Client'Class;
                        URI      : in String;
                        Reply    : out Response'Class);

   overriding
   procedure Do_Options (Manager  : in SC_Http_Manager;
                         Http     : in Client'Class;
                         URI      : in String;
                         Reply    : out Response'Class);

   --  Set the timeout for the connection.
   overriding
   procedure Set_Timeout (Manager : in SC_Http_Manager;
                          Http    : in Client'Class;
                          Timeout : in Duration);

   --  TLS factory used for HTTPS connections.  It creates an OpenSSL transport
   --  for each client connection.
   type SC_TLS_Factory (Decoded_Size : Server.Buffer_Length) is
      new SC_OpenSSL.Abstract_OpenSSL_Factory (Decoded_Size) with null record;

   --  No listening socket is used, this is never called.
   overriding
   function Create (Factory  : access SC_TLS_Factory;
                    Listener : access Server.Connections_Server'Class;
                    From     : GNAT.Sockets.Sock_Addr_Type)
                    return Server.Connection_Ptr;

   type SC_Factory_Access is access all Server.Connections_Factory'Class;
   type SC_Session_Access is access all Signaled.HTTP_Session_Signaled;

   --  A set of connection objects used to talk to a server: a connection
   --  server with its factory, and the HTTP session retained by a handle.
   type SC_Connection is record
      Factory : SC_Factory_Access;
      Srv     : Server.Connections_Server_Ptr;
      Session : SC_Session_Access;
      Handle  : Server.Handles.Handle;
   end record;

   type SC_Http_Request is new Util.Http.Mockups.Mockup_Request with record
      Timeout : Duration := 60.0;
      Http    : SC_Connection;  --  Plain HTTP connection set
      Tls     : SC_Connection;  --  HTTPS (TLS) connection set
   end record;
   type SC_Http_Request_Access is access all SC_Http_Request'Class;

   overriding
   procedure Finalize (Request : in out SC_Http_Request);

   type SC_Http_Response is new Util.Http.Mockups.Mockup_Response with null record;
   type SC_Http_Response_Access is access all SC_Http_Response'Class;

end Util.Http.Clients.SC;
