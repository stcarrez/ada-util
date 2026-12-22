-----------------------------------------------------------------------
--  util-encoders-ml -- Common module-lattice (ML) infrastructure
--  Copyright (C) 2026 Stephane Carrez
--  Written by Stephane Carrez (Stephane.Carrez@gmail.com)
--  SPDX-License-Identifier: Apache-2.0
-----------------------------------------------------------------------
with Interfaces;

--  The `Util.Encoders.ML` package is the common parent of the module-lattice
--  based algorithms standardized by NIST: ML-DSA (FIPS 204, digital
--  signatures, see `Util.Encoders.MLDSA`) and ML-KEM (FIPS 203, key
--  encapsulation, see `Util.Encoders.MLKEM`).
--
--  It holds the infrastructure shared by those algorithms: the generic
--  polynomial ring `ML.Ring` over `R_q = Z_q[X]/(X^256 + 1)` with the Number
--  Theoretic Transform (NTT), which each algorithm instantiates with its
--  own modulus q and twiddle factors.  The SHA3/SHAKE hash functions used
--  by both algorithms are provided by the `Util.Encoders.SHA3` package.
private package Util.Encoders.ML is

   --  Twiddle factors of the NTT in Montgomery form:
   --  Zetas (K) = zeta^bitrev(K) * 2^32 mod q, with bitrev the 8-bit reversal.
   --  Index 0 is unused by the NTT loops.
   type Zeta_Table is array (Natural range <>) of Interfaces.Unsigned_32;

end Util.Encoders.ML;
