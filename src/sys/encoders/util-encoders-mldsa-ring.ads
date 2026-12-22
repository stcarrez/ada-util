-----------------------------------------------------------------------
--  util-encoders-mldsa-ring -- Polynomial ring arithmetic for ML-DSA (FIPS 204)
--  Copyright (C) 2026 Stephane Carrez
--  Written by Stephane Carrez (Stephane.Carrez@gmail.com)
--  SPDX-License-Identifier: Apache-2.0
-----------------------------------------------------------------------
with Util.Encoders.ML.Ring;
with Util.Encoders.MLDSA.Ring_Data;

--  The `Util.Encoders.MLDSA.Ring` package is the ring R_q = Z_q[X]/(X^256 + 1)
--  used by ML-DSA (FIPS 204), with n = 256 coefficients, the modulus
--  q = 8380417 and the primitive 512-th root of unity zeta = 1753.  It is an
--  instantiation of the generic `Util.Encoders.ML.Ring` package (see that
--  package for the description of the arithmetic and of the NTT).
private package Util.Encoders.MLDSA.Ring is
   new Util.Encoders.ML.Ring
     (Q_In     => Ring_Data.Q,
      Zeta_In  => Ring_Data.Zeta,
      N_INV_In => Ring_Data.N_INV,
      QINV_In  => Ring_Data.QINV,
      Zetas_In => Ring_Data.Zetas)
   with Preelaborate => False;
