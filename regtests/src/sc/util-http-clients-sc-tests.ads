-----------------------------------------------------------------------
--  util-http-clients-sc-tests -- HTTP unit tests for Simple Components implementation
--  Copyright (C) 2026 Stephane Carrez
--  Written by Stephane Carrez (Stephane.Carrez@gmail.com)
--  SPDX-License-Identifier: Apache-2.0
-----------------------------------------------------------------------

with Util.Http.Clients.Tests;
package Util.Http.Clients.SC.Tests is
  new Util.Http.Clients.Tests.Http_Tests (Util.Http.Clients.SC.Register, "sc",
                                          With_Patch => False);
