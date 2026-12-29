-----------------------------------------------------------------------
--  util-encoders -- Encode/Decode streams and strings from one format to another
--  Copyright (C) 2009 - 2026 Stephane Carrez
--  Written by Stephane Carrez (Stephane.Carrez@gmail.com)
--  SPDX-License-Identifier: Apache-2.0
-----------------------------------------------------------------------
with Ada.Streams;
with Ada.Finalization;
with Interfaces;

--  = Encoders =
--  The `Util.Encoders` package defines the `Encoder` and `Decoder` types
--  which provide a mechanism to transform a stream from one format into
--  another format.  The basic encoder and decoder support `base16`,
--  `base32`, `base62`, `base64`, `base64url` and `sha1`.
--  The following code extract will encode in `base64`:
--
--    C : constant Encoder := Util.Encoders.Create ("base64");
--    S : constant String := C.Encode ("Ada is great!");
--
--  and the next code extract will decode the `base64`:
--
--    D : constant Decoder := Util.Encoders.Create ("base64");
--    S : constant String := D.Decode ("QWRhIGlzIGdyZWF0IQ==");
--
--  To use the packages described here, use the following GNAT project:
--
--    with "utilada_sys";
--
--  @include util-encoders-uri.ads
--
--  == Secret keys ==
--  The `Util.Encoders` package defines the `Secret_Key` limited type which is
--  intended to be used to hold secret keys.  The secret itself can only be
--  accessed from the `Util.Encoders` packages and its children.  When the object
--  representing the key is destroyed, the memory that hold the key is cleared.
--  The `Secret_Key` is basically used for AES encryption but could be used for
--  other purposes.  The secret key can be created from a string as follows:
--
--    Key : constant Util.Encoders.Secret_Key := Create ("password");
--
--  === Decoding ==
--  A secret key is a binary content that sometimes must be retrieved from another
--  format.  For example, it could be represented as a Base64 string.  To help
--  and reduce key leaks the `Decode_Key` function can be used.  The first step
--  is to obtain a `Decoder` object as described at begining:
--
--    D : constant Decoder := Util.Encoders.Create ("base64");
--    K : constant Secret_Key := Util.Encoders.Decode_Key (D, "cGFzc3dvcmQ=");
--
--  === Decrypting keys ===
--  The secret key can also be obtained by using the `Decrypt_Secret` procedure
--  provided by the AES package.  The procedure only accepts a binary content
--  and to decrypt that key it is also necessary to know a first encryption key.
--
--    Encrypted_Key : Ada.Streams.Stream_Element_Array := ...;
--    Decipher : Util.Encoders.AES.Decoder;
--    ...
--      Decipher.Set_Key (...);
--      Decipher.Decrypt_Secret (Encrypted_Key, Key);
--
--  @include util-encoders-kdf-pbkdf2.ads
--  @include util-encoders-kdf-hkdf.ads
--  @include util-encoders-random.ads
--  @include util-encoders-aes.ads
--  @include util-encoders-chacha20.ads
--  @include util-encoders-poly1305.ads
--  @include util-encoders-aead.ads
--  @include util-encoders-ed25519.ads
--  @include util-encoders-x25519.ads
--  @include util-encoders-ecdsa.ads
--  @include util-encoders-rsa.ads
--  @include util-encoders-mldsa.ads
--  @include util-encoders-mlkem.ads
--  @include util-encoders-ecc.ads
--  @include util-encoders-crc32.ads
--  @include util-encoders-sha3.ads
--
package Util.Encoders with Preelaborate is

   use Ada.Streams;

   Not_Supported  : exception;
   Encoding_Error : exception;

   --  Encoder/decoder for Base64 (RFC 4648)
   BASE_64     : constant String := "base64";

   --  Encoder/decoder for Base64 (RFC 4648) using the URL alphabet
   --  (+ and / are replaced by - and _)
   BASE_64_URL : constant String := "base64url";

   --  Encoder/decoder for Base62 (alphabet 0-9, A-Z, a-z)
   BASE_62     : constant String := "base62";

   --  Encoder/decoder for Base32 (RFC 4648)
   BASE_32     : constant String := "base32";

   --  Encoder/decoder for Base16 (RFC 4648)
   BASE_16     : constant String := "base16";
   HEX         : constant String := "hex";

   --  Encoder for SHA1 (RFC 3174)
   HASH_SHA1        : constant String := "sha1";
   HASH_SHA1_B64    : constant String := "sha1-base64";
   HASH_SHA1_B64URL : constant String := "sha1-base64url";

   --  ------------------------------
   --  Secret key
   --  ------------------------------
   --  A secret key of the given length, it cannot be copied and is safely erased.
   subtype Key_Length is Stream_Element_Offset range 1 .. Stream_Element_Offset'Last;

   type Secret_Key (Length : Key_Length) is limited private;

   --  Create the secret key from the password string.
   function Create (Password : in String) return Secret_Key
     with Pre => Password'Length > 0, Post => Create'Result.Length = Password'Length;

   procedure Create (Password : in String;
                     Key      : out Secret_Key)
     with Pre => Password'Length > 0, Post => Key.Length = Password'Length;

   procedure Create (Password : in Stream_Element_Array;
                     Key      : out Secret_Key)
     with Pre => Password'Length > 0, Post => Key.Length = Password'Length;

   --  Returns True if the key is filled with zeros.
   function Is_Zero (Key : in Secret_Key) return Boolean;

   --  ------------------------------
   --  Encoder context object
   --  ------------------------------
   --  The **Encoder** provides operations to encode and decode
   --  strings or stream of data from one format to another.
   --  The **Encoded** contains two **Transformer**
   --  which either *encodes* or *decodes* the stream.
   type Encoder is tagged limited private;

   --  Encodes the input string **Data** using the transformation
   --  rules provided by the **E** encoder.
   --
   --  Returns the encoded string.
   --
   --  Raises the **Encoding_Error** exception if the source string
   --  cannot be encoded.
   --  Raises the **Not_Supported** exception if the encoding is not
   --  supported.
   function Encode (E    : in Encoder;
                    Data : in String) return String;
   function Encode_Binary (E    : in Encoder;
                           Data : in Ada.Streams.Stream_Element_Array) return String;

   function Encode_Unsigned_16 (E     : in Encoder;
                                Value : in Interfaces.Unsigned_16) return String;
   function Encode_Unsigned_32 (E     : in Encoder;
                                Value : in Interfaces.Unsigned_32) return String;
   function Encode_Unsigned_64 (E     : in Encoder;
                                Value : in Interfaces.Unsigned_64) return String;

   --  Create the encoder object for the specified encoding format.
   function Create (Name : in String) return Encoder;

   type Decoder is tagged limited private;

   --  Decodes the input string **Data** using the transformation
   --  rules provided by the **E** encoder.
   --
   --  Returns the encoded string.
   --
   --  Raises the **Encoding_Error** exception if the source string
   --  cannot be decoded.
   --  Raises the **Not_Supported** exception if the decoding is not
   --  supported.
   function Decode (E    : in Decoder;
                    Data : in String) return String;
   function Decode_Binary (E    : in Decoder;
                           Data : in String) return Ada.Streams.Stream_Element_Array;
   function Decode_Key (E    : in Decoder'Class;
                        Data : in String) return Secret_Key;

   --  Create the decoder object for the specified encoding format.
   function Create (Name : in String) return Decoder;

   --  ------------------------------
   --  Stream Transformation interface
   --  ------------------------------
   --  The **Transformer** interface defines the operation to transform
   --  a stream from one data format to another.
   type Transformer is limited interface;
   type Transformer_Access is access all Transformer'Class;

   --  Transform the input array represented by **Data** into
   --  the output array **Into**.  The transformation made by
   --  the object can be of any nature (Hex encoding, Base64 encoding,
   --  Hex decoding, Base64 decoding, encryption, compression, ...).
   --
   --  If the transformer does not have enough room to write the result,
   --  it must return in **Encoded** the index of the last encoded
   --  position in the **Data** array.
   --
   --  The transformer returns in **Last** the last valid position
   --  in the output array **Into**.
   --
   --  The **Encoding_Error** exception is raised if the input
   --  array cannot be transformed.
   procedure Transform (E       : in out Transformer;
                        Data    : in Ada.Streams.Stream_Element_Array;
                        Into    : out Ada.Streams.Stream_Element_Array;
                        Last    : out Ada.Streams.Stream_Element_Offset;
                        Encoded : out Ada.Streams.Stream_Element_Offset) is abstract;

   --  Finish encoding the input array.
   procedure Finish (E    : in out Transformer;
                     Into : in out Ada.Streams.Stream_Element_Array;
                     Last : in out Ada.Streams.Stream_Element_Offset) is null;

   --  Transform the input string **Data** using the transformation
   --  rules provided by the **E** transformer.
   --
   --  Returns the transformed string.
   --
   --  Raises the **Encoding_Error** exception if the source string
   --  cannot be transformed
   function Transform (E    : in out Transformer'Class;
                       Data : in String) return String;

   --  Transform the input string **Data** using the transformation
   --  rules provided by the **E** transformer.
   --
   --  Returns the transformed string.
   --
   --  Raises the **Encoding_Error** exception if the source string
   --  cannot be transformed
   function Transform (E    : in out Transformer'Class;
                       Data : in Ada.Streams.Stream_Element_Array) return String;
   function Transform (E    : in out Transformer'Class;
                       Data : in Ada.Streams.Stream_Element_Array)
                       return Ada.Streams.Stream_Element_Array;

   --  Transform the input string **Data** using the transformation
   --  rules provided by the **E** transformer and return the data in
   --  the **Into** array, setting **Last** to the last index.
   --
   --  Raises the **Encoding_Error** exception if the source string
   --  cannot be transformed
   procedure Transform (E    : in out Transformer'Class;
                        Data : in String;
                        Into : out Ada.Streams.Stream_Element_Array;
                        Last : out Ada.Streams.Stream_Element_Offset);

   --  Encode the value represented by `Val` in the stream array `Into` starting
   --  at position `Pos` in that array.  The value is encoded using LEB128 format, 7-bits
   --  at a time until all non zero bits are written.  The `Last` parameter is updated
   --  to indicate the position of the last valid byte written in `Into`.
   procedure Encode_LEB128 (Into  : in out Ada.Streams.Stream_Element_Array;
                            Pos   : in Ada.Streams.Stream_Element_Offset;
                            Val   : in Interfaces.Unsigned_64;
                            Last  : out Ada.Streams.Stream_Element_Offset);

   --  Decode from the byte array `From` the value represented as LEB128 format starting
   --  at position `Pos` in that array.  After decoding, the `Last` index is updated
   --  to indicate the last position in the byte array.
   procedure Decode_LEB128 (From  : in Ada.Streams.Stream_Element_Array;
                            Pos   : in Ada.Streams.Stream_Element_Offset;
                            Val   : out Interfaces.Unsigned_64;
                            Last  : out Ada.Streams.Stream_Element_Offset);

   --  Load a 32-bit little-endian value from the byte array **Data** starting
   --  at position **Offset**.
   function Load_LE32 (Data   : in Ada.Streams.Stream_Element_Array;
                       Offset : in Ada.Streams.Stream_Element_Offset)
                       return Interfaces.Unsigned_32;
   pragma Inline_Always (Load_LE32);

   --  Store the 32-bit value **Value** as a little-endian value in the byte array
   --  **Data** starting at position **Offset**.
   procedure Store_LE32 (Value  : in Interfaces.Unsigned_32;
                         Data   : out Ada.Streams.Stream_Element_Array;
                         Offset : in Ada.Streams.Stream_Element_Offset);
   pragma Inline_Always (Store_LE32);

   --  Load a 32-bit big-endian value from the byte array **Data** starting
   --  at position **Offset**.
   function Load_BE32 (Data   : in Ada.Streams.Stream_Element_Array;
                       Offset : in Ada.Streams.Stream_Element_Offset)
                       return Interfaces.Unsigned_32;
   pragma Inline_Always (Load_BE32);

   --  Store the 32-bit value **Value** as a big-endian value in the byte array
   --  **Data** starting at position **Offset**.
   procedure Store_BE32 (Data   : in out Ada.Streams.Stream_Element_Array;
                         Value  : in Interfaces.Unsigned_32;
                         Offset : in Ada.Streams.Stream_Element_Offset);
   pragma Inline_Always (Store_BE32);

private
   use Ada.Finalization;

   type Secret_Key (Length : Key_Length) is limited new Limited_Controlled with record
      Secret : Ada.Streams.Stream_Element_Array (1 .. Length) := [others => 0];
   end record;

   overriding
   procedure Finalize (Object : in out Secret_Key);

   --  Transform the input data into the target string.
   procedure Convert (E    : in out Transformer'Class;
                      Data : in Ada.Streams.Stream_Element_Array;
                      Into : out String);

   type Encoder is limited new Limited_Controlled with record
      Encode : Transformer_Access := null;
   end record;

   --  Delete the transformers
   overriding
   procedure Finalize (E : in out Encoder);

   type Decoder is limited new Limited_Controlled with record
      Decode : Transformer_Access := null;
   end record;

   --  Delete the transformers
   overriding
   procedure Finalize (E : in out Decoder);

end Util.Encoders;
