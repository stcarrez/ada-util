# Ada Utility Library

[![Alire](https://img.shields.io/endpoint?url=https://alire.ada.dev/badges/utilada.json)](https://alire.ada.dev/crates/utilada)
[![Alire](https://img.shields.io/endpoint?url=https://alire.ada.dev/badges/utilada_lzma.json)](https://alire.ada.dev/crates/utilada_lzma)
[![Alire](https://img.shields.io/endpoint?url=https://alire.ada.dev/badges/utilada_curl.json)](https://alire.ada.dev/crates/utilada_curl)
[![Alire](https://img.shields.io/endpoint?url=https://alire.ada.dev/badges/utilada_unit.json)](https://alire.ada.dev/crates/utilada_unit)
[![Alire](https://img.shields.io/endpoint?url=https://alire.ada.dev/badges/utilada_xml.json)](https://alire.ada.dev/crates/utilada_xml)
[![Alire](https://img.shields.io/endpoint?url=https://alire.ada.dev/badges/utilada_aws.json)](https://alire.ada.dev/crates/utilada_aws)
[![Ada 2022](https://img.shields.io/badge/2022-inside-green?logo=ada&logoColor=white&logoSize=auto)](https://adaic.org/ada-resources/standards/ada22)
[![Build Status](https://img.shields.io/endpoint?url=https://porion.vacs.fr/porion/api/v1/projects/ada-util/badges/build.json)](https://porion.vacs.fr/porion/projects/view/ada-util/summary)
[![Test Status](https://img.shields.io/endpoint?url=https://porion.vacs.fr/porion/api/v1/projects/ada-util/badges/tests.json)](https://porion.vacs.fr/porion/projects/view/ada-util/xunits)
[![Coverage](https://img.shields.io/endpoint?url=https://porion.vacs.fr/porion/api/v1/projects/ada-util/badges/coverage.json)](https://porion.vacs.fr/porion/projects/view/ada-util/summary)
[![Documentation Status](https://readthedocs.org/projects/ada-util/badge/?version=latest)](https://ada-util.readthedocs.io/en/latest/?badge=latest)
[![Download](https://img.shields.io/badge/download-2.9.0-brightgreen.svg)](http://download.vacs.fr/ada-util/ada-util-2.9.0.tar.gz)
[![License](https://img.shields.io/badge/license-APACHE2-blue.svg)](LICENSE)
[![GitLab](https://img.shields.io/badge/repo-GitLab-6C488A.svg)](https://gitlab.com/stcarrez/ada-util)
[![Commits](https://img.shields.io/github/commits-since/stcarrez/ada-util/2.9.0.svg)](Commits)

This Ada library contains various utility packages for building
Ada applications.  This includes:

* A configurable and flexible logging framework close to Java log4j framework,
* Support for INI and property files,
* A serialization/deserialization framework for XML, JSON, CSV, Forms
* Ada beans framework,
* Encoding/decoding framework (Base16, Base32, Base64, SHA, HMAC-SHA, AES256, AEAD, PBKDF2, ECC, CRC32,
  ChaCha20, Poly1305, Ed25519, X25519, ECDSA, RSA, ML-DSA, ML-KEM),
* A composing stream framework (raw, files, buffers, pipes, sockets, encryption, decryption, LZMA compression, LZMA decompression),
* Several concurrency tools (reference counters, counters, pools, fifos, arrays),
* Process creation and pipes,
* Support for loading shared libraries (on Windows or Unix),
* HTTP client library on top of CURL, AWS or Simple Components.

Ada Util also provides a small test utility library on top of
Ahven or AUnit to help in writing unit tests.  Ahven is the default testing
framework as it provides better reports.

## Version 2.10.0 - Under development
  - Add the Util.Http.Clients.SC HTTP client backend on top of the Simple Components
    library with the new utilada_simple_components crate (GET, HEAD, POST, PUT, DELETE, OPTIONS),
    with HTTPS support through OpenSSL (default verify paths)
  - Feature #74: expose a non blocking termination check (or a Wait with timeout)
  - Feature #73: Set_Terminal_Size, to give the allocated pseudo terminal a window size
  - New encoder/decoder for Base62
  - New encoder for CRC32, Poly1305
  - Add random bytes and token generation with several generators suitable for
    nonce, secret keys, access tokens...
  - Add Ed25519 digital signature signing and verification (RFC 8032)
  - Add SHA3 and SHAKE hash functions (FIPS 202) with the Util.Encoders.SHA3 package
  - Add the Util.Encoders.ML common package with the generic ML.Ring polynomial ring
    (NTT over R_q = Z_q[X]/(X^256+1)) shared by ML-DSA and ML-KEM (FIPS 203, FIPS 204)
  - Add the polynomial ring arithmetic (NTT) for ML-DSA with Util.Encoders.MLDSA.Ring (FIPS 204)
  - Add ML-DSA-44 digital signature (KeyGen, Sign, Verify) with the Util.Encoders.MLDSA
    package in pure Ada (FIPS 204)
  - Add HKDF generic package (RFC 5869) with instantiation with HMAC-256 and HMAC-512
  - Add X25519 key exchange (RFC 7748)
  - Add Get_Value/Get_String/Get_Integer/Get_Boolean operations with a default value
    on Util.Beans.Objects.Object to read a bean property safely
  - Add Long_Integer_Property and Long_Long_Integer_Property to Util.Properties.Basic
  - Support Ada 2022 generalized iteration on Util.Beans.Objects.Iterators.Iterator
    (Iterable aspect): for E of Iterators.First (Obj) loop ... end loop;
    the Ada 2012 Iterate iterator object moved to the new child package
    Util.Beans.Objects.Iterators.Interfaces
  - Add Is_Bean, Has_Value and Set_Value_Or_Raise operations on Util.Beans.Objects.Object
    to check bean objects and read/set bean properties safely
  - Add Exists_Manager to Util.Properties to check that a property name is a section
  - Add Normalize_Path, Is_Safe_Path, Compose_Safe_Path and Find_Safe_File_Path to
    Util.Files to compose file paths safely and prevent path traversal attacks
  - Add the Util.Beans.Objects.Paths package to navigate an object tree with a
    dot-separated path (Get_Value, Has_Value, Get_String, Get_Integer,
    Get_Boolean with a default value), with 0-based array indexes
  - Add the Util.AVL generic package: an AVL tree map with cursor iteration
    in key order and a Touch/Expire expiration queue
  - Add the Util.Log.Filters generic package to apply a transformation on a
    log parameter only when the corresponding log level is enabled
  - Add SameSite support to Util.Http.Cookies with the Same_Site_Type
    enumeration and the Get_Same_Site/Set_Same_Site operations; the attribute
    is emitted by To_Http_Header and recognized by Get_Cookies

## Version 2.9.0  - Jun 2026
  - Feature #67: Add To_Nanoseconds and To_Ada_Time to solve GNAT warnings
  - Feature #68: Log rolling file with LZMA compression

[List all versions](https://github.com/stcarrez/ada-util/blob/master/NEWS.md)

## Using with Alire

If you are using [Alire](https://alire.ada.dev/) in your project, run the following command
within your [Alire](https://alire.ada.dev/) project to use the library:

```
alr with utilada
```

Depending on your project, you may need one or some of the following other components:

```
alr with utilada_aws
alr with utilada_curl
alr with utilada_simple_components
alr with utilada_lzma
alr with utilada_unit
alr with utilada_xml
```

## Using without Alire

If you don't have [Alire](https://alire.ada.dev/) or want to build and install the library
on a specific place, run a `setup` command to configure the build as well as installation
directory.
For a detailed description on how you can configure, build and install the library
refer to the [Installation](https://ada-util.readthedocs.io/en/latest/Installation/) guide.
Otherwise, you can easily configure and build the library with the steps described below.

The support for AWS, Curl, Simple Components, LZMA and XML/Ada are enabled only
when a `HAVE_XXX=yes` configuration variable has defined.  Run the setup command
that records in the `Makefile.conf` the configuration you want to build.

The `HAVE_ALIRE` configuration allows you to build with [Alire](https://alire.ada.dev/) or not.

The `UTIL_OS` configuration is mandatory for the setup to indicate the build host configuration.
It must one of the allowed values defined in `utilada_conf.gpr` GNAT project in the
`Os_Version_Type` declaration:

```
   type Os_Version_Type is ("none", "unix", "windows",
                            "linux32", "linux64", "win32", "win64", "macos64",
                            "netbsd32", "netbsd64", "freebsd32", "freebsd64",
                            "openbsd32", "openbsd64");
```

The example below enables the XML/Ada and AWS components but disables
the Curl, Simple Components and LZMA support and disables the use of [Alire](https://alire.ada.dev/) to build
the library.

```
make setup BUILD=debug PREFIX=/build/install \
  UTIL_OS=linux64 \
  HAVE_XML_ADA=yes HAVE_AWS=yes HAVE_SIMPLE_COMPONENTS=no \
  HAVE_CURL=no HAVE_LZMA=no HAVE_ALIRE=no
```

Then build, run the unit tests and install by using:

```
make
make test
make install
```

To use the installed libraries, make sure your `ADA_PROJECT_PATH` contains the directory
where you installed the libraries (configured by the `PREFIX=<path>` option in the setup phase).
The installed GNAT projects are the same as those used when using [Alire](https://alire.ada.dev/).

## Building with GNAT 14 and below

If your GNAT compiler is GNAT 14 or below, the `Ada.Calendar.Conversions.To_Ada_Time_64` function
is not available.  You must build and use the legacy `To_Ada_Time` function.  For this, update
the configuration by running:

```
make setup UTIL_TIME_64=no
```

and follow the build instruction.

With Alire, you may add the option `-XUTIL_TIME_64=no`

# Samples

The samples are built by using:
```
cd samples
alr build
```   

or by running:

```
make samples
```


| Package              | Example                                                                      |
|----------------------|------------------------------------------------------------------------------|
| `Util.Dates.Formats` | [date.adb](https://github.com/stcarrez/ada-util/tree/master/samples/src/date.adb)|
| `Util.Beans.Objects` | [objcalc.adb](https://github.com/stcarrez/ada-util/tree/master/samples/src/objcalc.adb), [jsonobj.adb](https://github.com/stcarrez/ada-util/tree/master/samples/src/jsonobj.adb), [jsonread.adb](https://github.com/stcarrez/ada-util/tree/master/samples/src/jsonread.adb), [bean_access.adb](https://github.com/stcarrez/ada-util/tree/master/samples/src/bean_access.adb)|
| `Util.Beans.Objects.Maps` | [jsonobj.adb](https://github.com/stcarrez/ada-util/tree/master/samples/src/jsonobj.adb), [genentities.adb](https://github.com/stcarrez/ada-util/tree/master/samples/src/genentities.adb)|
| `Util.Beans.Objects.Vectors` | [datasets.adb](https://github.com/stcarrez/ada-util/tree/master/samples/src/datasets.adb), [jsonobj.adb](https://github.com/stcarrez/ada-util/tree/master/samples/src/jsonobj.adb)|
| `Util.Beans.Objects.Datasets` | [datasets.adb](https://github.com/stcarrez/ada-util/tree/master/samples/src/datasets.adb)|
| `Util.Beans.Objects.Iterators` | [jsonread.adb](https://github.com/stcarrez/ada-util/tree/master/samples/src/jsonread.adb)|
| `Util.Beans.Objects.Paths` | [json_paths.adb](https://github.com/stcarrez/ada-util/tree/master/samples/src/json_paths.adb)|
| `Util.Encoders` | [encodes.adb](https://github.com/stcarrez/ada-util/tree/master/samples/src/encodes.adb) |
| `Util.Encoders.AES` | [decrypt.adb](https://github.com/stcarrez/ada-util/tree/master/samples/src/decrypt.adb), [encrypt.adb](https://github.com/stcarrez/ada-util/tree/master/samples/src/encrypt.adb), [decrypt_array.adb](https://github.com/stcarrez/ada-util/tree/master/samples/src/decrypt_array.adb), [encrypt_array.adb](https://github.com/stcarrez/ada-util/tree/master/samples/src/encrypt_array.adb) |
| `Util.Encoders.Ed25519` | [sign_ed25519.adb](https://github.com/stcarrez/ada-util/tree/master/samples/src/sign_ed25519.adb), [verify_ed25519.adb](https://github.com/stcarrez/ada-util/tree/master/samples/src/verify_ed25519.adb) |
| `Util.Encoders.MLKEM` | [mlkem_keygen.adb](https://github.com/stcarrez/ada-util/tree/master/samples/src/mlkem_keygen.adb), [mlkem_crypt.adb](https://github.com/stcarrez/ada-util/tree/master/samples/src/mlkem_crypt.adb), [mlkem_decrypt.adb](https://github.com/stcarrez/ada-util/tree/master/samples/src/mlkem_decrypt.adb) |
| `Util.Encoders.RSA` | [sign_rsa.adb](https://github.com/stcarrez/ada-util/tree/master/samples/src/sign_rsa.adb), [verify_rsa.adb](https://github.com/stcarrez/ada-util/tree/master/samples/src/verify_rsa.adb) |
| `Util.Encoders.SHA256` | [sha256.adb](https://github.com/stcarrez/ada-util/tree/master/samples/src/sha256.adb) |
| `Util.Files` | [realpath.adb](https://github.com/stcarrez/ada-util/tree/master/samples/src/realpath.adb), [gperfhash.adb](https://github.com/stcarrez/ada-util/tree/master/samples/src/gperfhash.adb) |
| `Util.Files.Rolling` | [rolling_file.adb](https://github.com/stcarrez/ada-util/tree/master/samples/src/rolling_file.adb) |
| `Util.Files.Walk` | [tree.adb](https://github.com/stcarrez/ada-util/tree/master/samples/src/tree.adb) |
| `Util.Http.Clients` | [wget.adb](https://github.com/stcarrez/ada-util/tree/master/samples-curl/src/wget.adb) |
| `Util.Log.Loggers` | [log.adb](https://github.com/stcarrez/ada-util/tree/master/samples/src/log.adb), [syslog_appenders.adb](https://github.com/stcarrez/ada-util/tree/master/samples/src/syslog_appenders.adb), [multipro_refs.adb](https://github.com/stcarrez/ada-util/tree/master/samples/src/multipro_refs.adb), [date.adb](https://github.com/stcarrez/ada-util/tree/master/samples/src/date.adb), [xmlrd.adb](https://github.com/stcarrez/ada-util/tree/master/samples/src/xmlrd.adb), [gperfhash.adb](https://github.com/stcarrez/ada-util/tree/master/samples/src/gperfhash.adb), [multipro.adb](https://github.com/stcarrez/ada-util/tree/master/samples/src/multipro.adb), [mapping.adb](https://github.com/stcarrez/ada-util/tree/master/samples/src/mapping.adb), [csv_city.adb](https://github.com/stcarrez/ada-util/tree/master/samples/src/csv_city.adb), [bundles.adb](https://github.com/stcarrez/ada-util/tree/master/samples/src/bundles.adb) |
| `Util.Measures` | [measures.adb](https://github.com/stcarrez/ada-util/tree/master/samples/src/measures.adb) |
| `Util.Processes` | [launch.adb](https://github.com/stcarrez/ada-util/tree/master/samples/src/launch.adb), [env.adb](https://github.com/stcarrez/ada-util/tree/master/samples/src/env.adb), [popen.adb](https://github.com/stcarrez/ada-util/tree/master/samples/src/popen.adb) |
| `Util.Properties` | [properties.adb](https://github.com/stcarrez/ada-util/tree/master/samples/src/properties.adb), [proplist.adb](https://github.com/stcarrez/ada-util/tree/master/samples/src/proplist.adb), [prop_sections.adb](https://github.com/stcarrez/ada-util/tree/master/samples/src/prop_sections.adb), [bundles.adb](https://github.com/stcarrez/ada-util/tree/master/samples/src/bundles.adb) |
| `Util.Refs` | [multipro_refs.adb](https://github.com/stcarrez/ada-util/tree/master/samples/src/multipro_refs.adb) |
| `Util.Streams.AES` | [decrypt.adb](https://github.com/stcarrez/ada-util/tree/master/samples/src/decrypt.adb), [encrypt.adb](https://github.com/stcarrez/ada-util/tree/master/samples/src/encrypt.adb) |
| `Util.Streams.Base64` | [lzma_encrypt_b64.adb](https://github.com/stcarrez/ada-util/tree/master/samples-lzma/src/lzma_encrypt_b64.adb), [lzma_decrypt_b64.adb](https://github.com/stcarrez/ada-util/tree/master/samples-lzma/src/lzma_decrypt_b64.adb), [dumpcert.adb](https://github.com/stcarrez/ada-util/tree/master/samples/src/dumpcert.adb) |
| `Util.Streams.Buffered.Parts` | [multipart.adb](https://github.com/stcarrez/ada-util/tree/master/samples/src/multipart.adb), [dumpcert.adb](https://github.com/stcarrez/ada-util/tree/master/samples/src/dumpcert.adb) |
| `Util.Streams.Files` | [copy.adb](https://github.com/stcarrez/ada-util/tree/master/samples/src/copy.adb), [sha256.adb](https://github.com/stcarrez/ada-util/tree/master/samples/src/sha256.adb), [compress.adb](https://github.com/stcarrez/ada-util/tree/master/samples-lzma/src/compress.adb), [decompress.adb](https://github.com/stcarrez/ada-util/tree/master/samples-lzma/src/decompress.adb), [decrypt.adb](https://github.com/stcarrez/ada-util/tree/master/samples/src/decrypt.adb), [encrypt.adb](https://github.com/stcarrez/ada-util/tree/master/samples/src/encrypt.adb), [lzma_encrypt.adb](https://github.com/stcarrez/ada-util/tree/master/samples-lzma/src/lzma_encrypt.adb), [lzma_decrypt.adb](https://github.com/stcarrez/ada-util/tree/master/samples-lzma/src/lzma_decrypt.adb) |
| `Util.Streams.Pipes` | [launch.adb](https://github.com/stcarrez/ada-util/tree/master/samples/src/launch.adb), [popen.adb](https://github.com/stcarrez/ada-util/tree/master/samples/src/popen.adb) |
| `Util.Serialize.IO.CSV` | [csv_city.adb](https://github.com/stcarrez/ada-util/tree/master/samples/src/csv_city.adb) |
| `Util.Serialize.IO.JSON` | [serialize.adb](https://github.com/stcarrez/ada-util/tree/master/samples/src/serialize.adb), [json.adb](https://github.com/stcarrez/ada-util/tree/master/samples/src/json.adb), [jsonobj.adb](https://github.com/stcarrez/ada-util/tree/master/samples/src/jsonobj.adb), [jsonread.adb](https://github.com/stcarrez/ada-util/tree/master/samples/src/jsonread.adb), [json_paths.adb](https://github.com/stcarrez/ada-util/tree/master/samples/src/json_paths.adb), [genentities.adb](https://github.com/stcarrez/ada-util/tree/master/samples/src/genentities.adb) |
| `Util.Serialize.IO.XML` | [serialize_xml.adb](https://github.com/stcarrez/ada-util/tree/master/samples/src/serialize_xml.adb), [xmi.adb](https://github.com/stcarrez/ada-util/tree/master/samples-xml/src/xmi.adb), [xmlrd.adb](https://github.com/stcarrez/ada-util/tree/master/samples/src/xmlrd.adb) |
| `Util.Serialize.Mappers` | [csv_reader.adb](https://github.com/stcarrez/ada-util/tree/master/samples/src/csv_reader.adb), [csv_city.adb](https://github.com/stcarrez/ada-util/tree/master/samples/src/csv_city.adb), [xmi.adb](https://github.com/stcarrez/ada-util/tree/master/samples-xml/src/xmi.adb), [xmlrd.adb](https://github.com/stcarrez/ada-util/tree/master/samples-xml/src/xmlrd.adb) |
| `Util.Serialize.Mappers.Record_Mapper` | [xmi.adb](https://github.com/stcarrez/ada-util/tree/master/samples-xml/src/xmi.adb), [xmlrd.adb](https://github.com/stcarrez/ada-util/tree/master/samples-xml/src/xmlrd.adb) |
| `Util.Serialize.Mappers.Vector_Mapper` | [json.adb](https://github.com/stcarrez/ada-util/tree/master/samples/src/json.adb), [xmlrd.adb](https://github.com/stcarrez/ada-util/tree/master/samples-xml/src/xmlrd.adb) |
| `Util.Strings` | [cut.adb](https://github.com/stcarrez/ada-util/tree/master/samples/src/cut.adb), [escape.adb](https://github.com/stcarrez/ada-util/tree/master/samples/src/escape.adb) |
| `Util.Strings.Tokenizers` | [cut.adb](https://github.com/stcarrez/ada-util/tree/master/samples/src/cut.adb), [escape.adb](https://github.com/stcarrez/ada-util/tree/master/samples/src/escape.adb) |
| `Util.Strings.Transforms` | [escape.adb](https://github.com/stcarrez/ada-util/tree/master/samples/src/escape.adb), [gperfhash.adb](https://github.com/stcarrez/ada-util/tree/master/samples/src/gperfhash.adb) |
| `Util.Strings.Vectors` | [gperfhash.adb](https://github.com/stcarrez/ada-util/tree/master/samples/src/gperfhash.adb) |

# Documentation

* [Ada Utility Library Programmer's Guide](https://ada-util.readthedocs.io/en/latest/) [PDF](https://github.com/stcarrez/ada-util/blob/master/docs/utilada-book.pdf)

# Articles

* [IO stream composition and serialization with Ada Utility Library](https://blog.vacs.fr/vacs/blogs/posts/2022/03/05/IO-stream-composition-and-serialization-with-Ada-Utility-Library)
* [Easy reading and writing files with Ada Utility Library](https://blog.vacs.fr/vacs/blogs/posts/2020/08/09/Easy-reading-and-writing-files-with-Ada-Utility-Library)
* [Process creation in Java and Ada](https://blog.vacs.fr/vacs/blogs/posts/2012/03/16/Process-creation-in-Java-and-Ada)
* [Ada perfect hash generation with gperfhash](https://blog.vacs.fr/vacs/blogs/posts/2012/01/16/Ada-perfect-hash-generation)
* [Aunit vs Ahven](https://blog.vacs.fr/vacs/blogs/posts/2011/11/27/Aunit-vs-Ahven)
