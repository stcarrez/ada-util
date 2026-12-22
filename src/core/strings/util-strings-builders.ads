-----------------------------------------------------------------------
--  util-strings-builders --  Set of strings
--  Copyright (C) 2013, 2018 Stephane Carrez
--  Written by Stephane Carrez (Stephane.Carrez@gmail.com)
--  SPDX-License-Identifier: Apache-2.0
-----------------------------------------------------------------------
with Util.Texts.Builders;

--  The **Util.Strings.Builders** package provides an instantiation
--  of a text builders for `Character` and `String` types.
package Util.Strings.Builders is new Util.Texts.Builders
  (Element_Type        => Character,
   Input               => String);
