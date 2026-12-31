# HTTP
The `Util.Http` package provides a set of APIs that allows applications to use
the HTTP protocol.  It defines a common interface on top of CURL, AWS or
Simple Components so that it is possible to use one of these two libraries
in a transparent manner.

## Client
The `Util.Http.Clients` package defines a set of API for an HTTP client to send
requests to an HTTP server.  Three drivers are available and packaged in separate
libraries:

| Alire setup                 | Description                                  |
| --------------------------- | -------------------------------------------- |
| alr with utilada_curl       | Provides the http support with CURL library  |
| alr with utilada_aws        | Provides the http support with Ada Web Server client |
| alr with                    | Provides the http support |
|  utilada_simple_components  |    with Simple Components client |

### GET request
To retrieve a content using the HTTP GET operation, a client instance must be created.
The response is returned in a specific object that must therefore be declared:

```Ada
Http     : Util.Http.Clients.Client;
Response : Util.Http.Clients.Response;
```

Before invoking the GET operation, the client can setup a number of HTTP headers.

```Ada
Http.Add_Header ("X-Requested-By", "wget");
```

The GET operation is performed when the `Get` procedure is called:

```Ada
Http.Get ("http://www.google.com", Response);
```

Once the response is received, the `Response` object contains the status of the
HTTP response, the HTTP reply headers and the body.  A response header can be obtained
by using the `Get_Header` function and the body using `Get_Body`:

```Ada
Body : constant String := Response.Get_Body;
```

## HTTP client with CURL
The `Util.Http.Clients.Curl` package provides an HTTP client backend for the
`Util.Http.Clients` package on top of the libcurl library.

To use it, register the CURL HTTP manager before creating a client and
execute the HTTP requests as usual:

```Ada
Util.Http.Clients.Curl.Register;
declare
   Http     : Util.Http.Clients.Client;
   Response : Util.Http.Clients.Response;
begin
   Http.Get ("https://www.google.com", Response);
   ...
end;
```

All the HTTP methods are supported: GET, HEAD, POST, PUT, PATCH, DELETE and
OPTIONS.  Both the `http` and `https` schemes are supported, the TLS
connection being handled by libcurl (the server certificate verification
follows the libcurl defaults).

Request headers set on the client are sent as-is with the request, whatever
the header name.  For the POST and PUT methods, the request body is sent
along with the `Content-Type` header as set on the client.  Response headers
are collected from the raw HTTP response header block, so any response
header is reported by `Get_Header`.

The `Set_Timeout` operation sets the libcurl timeout for the whole transfer
(`CURLOPT_TIMEOUT`): the value is truncated to whole seconds.  Connection
and transfer errors are reported with the `Connection_Error` exception.

## HTTP client with AWS
The `Util.Http.Clients.AWS` package provides an HTTP client backend for the
`Util.Http.Clients` package on top of the AWS (Ada Web Server) client.

To use it, register the AWS HTTP manager before creating a client and
execute the HTTP requests as usual:

```Ada
Util.Http.Clients.AWS.Register;
declare
   Http     : Util.Http.Clients.Client;
   Response : Util.Http.Clients.Response;
begin
   Http.Get ("https://www.google.com", Response);
   ...
end;
```

All the HTTP methods are supported: GET, HEAD, POST, PUT, PATCH, DELETE and
OPTIONS.  Both the `http` and `https` schemes are supported, the TLS
connection being handled by AWS.

Request headers set on the client are passed as-is to the AWS client,
whatever the header name; in particular the `Content-Type` header is sent
as provided for the POST and PUT methods.  The response status is mapped
from the AWS status codes, and a `408` (request timeout) response raises
the `Connection_Error` exception.

The `Set_Timeout` operation defines the connect, send, receive and response
timeouts used by the AWS client.

## HTTP client with Simple Components
The `Util.Http.Clients.SC` package provides an HTTP client backend for the
`Util.Http.Clients` package on top of the Simple Components library
(`GNAT.Sockets.Connection_State_Machine.HTTP_Client`).

To use it, register the SC HTTP manager before creating a client and
execute the HTTP requests as usual:

```Ada
Util.Http.Clients.SC.Register;
declare
   Http     : Util.Http.Clients.Client;
   Response : Util.Http.Clients.Response;
begin
   Http.Get ("https://www.google.com", Response);
   ...
end;
```

The supported HTTP methods are GET, HEAD, POST, PUT, DELETE and OPTIONS.
The PATCH method is not provided by the Simple Components HTTP client and
the `Util.Http.Clients.Patch` operation raises the `Connection_Error`
exception.

Both the `http` and `https` schemes are supported.  HTTPS uses the OpenSSL
support of Simple Components (`GNAT.Sockets.Server.OpenSSL`): the CA
certificates are loaded from the default OpenSSL verify paths with
`Set_Default_Verify_Paths` (the `SSL_CERT_DIR` and `SSL_CERT_FILE`
environment variables can be used to override them).

Request headers are transferred to the Simple Components HTTP session with
`Set_Request_Header`.  Only the headers known to the Simple Components
library can be sent, other headers are ignored.  For the POST and PUT
methods, the `Content-Type` request header is used as the MIME type of the
request content.  Note that the DELETE and OPTIONS methods of the Simple
Components HTTP client do not send the `Content-Type` header.


