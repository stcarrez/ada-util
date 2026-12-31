-----------------------------------------------------------------------
--  util-http-clients -- HTTP Clients
--  Copyright (C) 2011, 2012, 2015, 2017, 2020, 2022 Stephane Carrez
--  Written by Stephane Carrez (Stephane.Carrez@gmail.com)
--  SPDX-License-Identifier: Apache-2.0
-----------------------------------------------------------------------

with Ada.Finalization;

with Util.Streams.Texts;
with Util.Serialize.IO.Form;
with Util.Http.Cookies;

--  == Client ==
--  The `Util.Http.Clients` package defines a set of API for an HTTP client to send
--  requests to an HTTP server.  Three drivers are available and packaged in separate
--  libraries:
--
--  | Alire setup                 | Description                                  |
--  | --------------------------- | -------------------------------------------- |
--  | alr with utilada_curl       | Provides the http support with CURL library  |
--  | alr with utilada_aws        | Provides the http support with Ada Web Server client |
--  | alr with                    | Provides the http support |
--  |  utilada_simple_components  |    with Simple Components client |
--
--  === GET request ===
--  To retrieve a content using the HTTP GET operation, a client instance must be created.
--  The response is returned in a specific object that must therefore be declared:
--
--    Http     : Util.Http.Clients.Client;
--    Response : Util.Http.Clients.Response;
--
--  Before invoking the GET operation, the client can setup a number of HTTP headers.
--
--    Http.Add_Header ("X-Requested-By", "wget");
--
--  The GET operation is performed when the `Get` procedure is called:
--
--    Http.Get ("http://www.google.com", Response);
--
--  Once the response is received, the `Response` object contains the status of the
--  HTTP response, the HTTP reply headers and the body.  A response header can be obtained
--  by using the `Get_Header` function and the body using `Get_Body`:
--
--    Body : constant String := Response.Get_Body;
--
--  @include util-http-clients-curl.ads
--  @include util-http-clients-aws.ads
--  @include util-http-clients-sc.ads
package Util.Http.Clients is

   Connection_Error : exception;

   type Form_Data is limited new Util.Serialize.IO.Form.Output_Stream with private;

   procedure Initialize (Form : in out Form_Data;
                         Size : in Positive);

   --  ------------------------------
   --  Http response
   --  ------------------------------
   --  The **Response** type represents a response returned by an HTTP request.
   type Response is limited new Abstract_Response with private;

   --  Returns a boolean indicating whether the named response header has already
   --  been set.
   overriding
   function Contains_Header (Reply : in Response;
                             Name  : in String) return Boolean;

   --  Returns the value of the specified response header as a String. If the response
   --  did not include a header of the specified name, this method returns null.
   --  If there are multiple headers with the same name, this method returns the
   --  first head in the request. The header name is case insensitive. You can use
   --  this method with any response header.
   overriding
   function Get_Header (Reply  : in Response;
                        Name   : in String) return String;

   --  Sets a message header with the given name and value. If the header had already
   --  been set, the new value overwrites the previous one. The containsHeader
   --  method can be used to test for the presence of a header before setting its value.
   overriding
   procedure Set_Header (Reply    : in out Response;
                         Name     : in String;
                         Value    : in String);

   --  Adds a request header with the given name and value.
   --  This method allows request headers to have multiple values.
   overriding
   procedure Add_Header (Reply   : in out Response;
                         Name    : in String;
                         Value   : in String);

   --  Iterate over the response headers and executes the **Process** procedure.
   overriding
   procedure Iterate_Headers (Reply   : in Response;
                              Process : not null access
                                procedure (Name  : in String;
                                           Value : in String));

   --  Get the response body as a string.
   overriding
   function Get_Body (Reply : in Response) return String;
   overriding
   function Get_Body (Reply : in Response) return Util.Blobs.Blob_Ref;

   --  Get the response status code.
   overriding
   function Get_Status (Reply : in Response) return Natural;

   --  ------------------------------
   --  Http client
   --  ------------------------------
   --  The **Client** type allows to execute HTTP GET/POST requests.
   type Client is limited new Abstract_Request with private;
   type Client_Access is access all Client;

   --  Returns a boolean indicating whether the named response header has already
   --  been set.
   overriding
   function Contains_Header (Request : in Client;
                             Name    : in String) return Boolean;

   --  Returns the value of the specified request header as a String. If the request
   --  did not include a header of the specified name, this method returns null.
   --  If there are multiple headers with the same name, this method returns the
   --  first head in the request. The header name is case insensitive. You can use
   --  this method with any response header.
   overriding
   function Get_Header (Request : in Client;
                        Name    : in String) return String;

   --  Sets a header with the given name and value. If the header had already
   --  been set, the new value overwrites the previous one. The containsHeader
   --  method can be used to test for the presence of a header before setting its value.
   overriding
   procedure Set_Header (Request  : in out Client;
                         Name     : in String;
                         Value    : in String);

   --  Adds a header with the given name and value.
   --  This method allows headers to have multiple values.
   overriding
   procedure Add_Header (Request  : in out Client;
                         Name     : in String;
                         Value    : in String);

   --  Iterate over the request headers and executes the **Process** procedure.
   overriding
   procedure Iterate_Headers (Request : in Client;
                              Process : not null access
                                procedure (Name  : in String;
                                           Value : in String));

   --  Removes all headers with the given name.
   procedure Remove_Header (Request : in out Client;
                            Name    : in String);

   --  Adds the specified cookie to the request.  This method can be called multiple
   --  times to set more than one cookie.
   procedure Add_Cookie (Http   : in out Client;
                         Cookie : in Util.Http.Cookies.Cookie);

   --  Set the timeout for the connection.
   procedure Set_Timeout (Request : in out Client;
                          Timeout : in Duration);

   --  Execute an http GET request on the given URL.  Additional request parameters,
   --  cookies and headers should have been set on the client object.
   procedure Get (Request  : in out Client;
                  URL      : in String;
                  Reply    : out Response'Class);

   --  Execute an http POST request on the given URL.  The post data is passed in **Data**.
   --  Additional request cookies and headers should have been set on the client object.
   procedure Post (Request : in out Client;
                   URL     : in String;
                   Data    : in String;
                   Reply   : out Response'Class);
   procedure Post (Request : in out Client;
                   URL     : in String;
                   Data    : in Form_Data'Class;
                   Reply   : out Response'Class);

   --  Execute an http PUT request on the given URL.  The post data is passed in **Data**.
   --  Additional request cookies and headers should have been set on the client object.
   procedure Put (Request : in out Client;
                  URL     : in String;
                  Data    : in String;
                  Reply   : out Response'Class);

   --  Execute an http PATCH request on the given URL.  The post data is passed in **Data**.
   --  Additional request cookies and headers should have been set on the client object.
   procedure Patch (Request : in out Client;
                    URL     : in String;
                    Data    : in String;
                    Reply   : out Response'Class);

   --  Execute a http DELETE request on the given URL.
   procedure Delete (Request : in out Client;
                     URL     : in String;
                     Reply   : out Response'Class);

   --  Execute an http HEAD request on the given URL.  Additional request parameters,
   --  cookies and headers should have been set on the client object.
   procedure Head (Request  : in out Client;
                   URL      : in String;
                   Reply    : out Response'Class);

   --  Execute an http OPTIONS request on the given URL.  Additional request parameters,
   --  cookies and headers should have been set on the client object.
   procedure Options (Request  : in out Client;
                      URL      : in String;
                      Reply    : out Response'Class);

private

   subtype Http_Request is Abstract_Request;
   subtype Http_Request_Access is Abstract_Request_Access;

   subtype Http_Response is Abstract_Response;
   subtype Http_Response_Access is Abstract_Response_Access;

   type Http_Manager is interface;
   type Http_Manager_Access is access all Http_Manager'Class;

   procedure Create (Manager  : in Http_Manager;
                     Http     : in out Client'Class) is abstract;

   procedure Do_Get (Manager  : in Http_Manager;
                     Http     : in Client'Class;
                     URI      : in String;
                     Reply    : out Response'Class) is abstract;

   procedure Do_Head (Manager  : in Http_Manager;
                      Http     : in Client'Class;
                      URI      : in String;
                      Reply    : out Response'Class) is abstract;

   procedure Do_Post (Manager  : in Http_Manager;
                      Http     : in Client'Class;
                      URI      : in String;
                      Data     : in String;
                      Reply    : out Response'Class) is abstract;

   procedure Do_Put (Manager  : in Http_Manager;
                     Http     : in Client'Class;
                     URI      : in String;
                     Data     : in String;
                     Reply    : out Response'Class) is abstract;

   procedure Do_Patch (Manager  : in Http_Manager;
                       Http     : in Client'Class;
                       URI      : in String;
                       Data     : in String;
                       Reply    : out Response'Class) is abstract;

   procedure Do_Delete (Manager  : in Http_Manager;
                        Http     : in Client'Class;
                        URI      : in String;
                        Reply    : out Response'Class) is abstract;

   procedure Do_Options (Manager  : in Http_Manager;
                         Http     : in Client'Class;
                         URI      : in String;
                         Reply    : out Response'Class) is abstract;

   --  Set the timeout for the connection.
   procedure Set_Timeout (Manager : in Http_Manager;
                          Http    : in Client'Class;
                          Timeout : in Duration) is abstract;

   Default_Http_Manager : Http_Manager_Access;

   type Response is limited new Ada.Finalization.Limited_Controlled
     and Abstract_Response with record
      Delegate : Abstract_Response_Access;
   end record;

   --  Free the resource used by the response.
   overriding
   procedure Finalize (Reply : in out Response);

   type Client is limited new Ada.Finalization.Limited_Controlled
     and Abstract_Request with record
      Manager  : Http_Manager_Access;
      Delegate : Http_Request_Access;
   end record;

   --  Initialize the client
   overriding
   procedure Initialize (Http : in out Client);

   overriding
   procedure Finalize (Http : in out Client);

   type Form_Data is limited new Util.Serialize.IO.Form.Output_Stream with record
      Buffer : aliased Util.Streams.Texts.Print_Stream;
   end record;

end Util.Http.Clients;
