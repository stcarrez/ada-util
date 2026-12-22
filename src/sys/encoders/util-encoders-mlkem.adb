-----------------------------------------------------------------------
--  util-encoders-mlkem -- ML-KEM key encapsulation mechanism (FIPS 203)
--  Copyright (C) 2026 Stephane Carrez
--  Written by Stephane Carrez (Stephane.Carrez@gmail.com)
--  SPDX-License-Identifier: Apache-2.0
-----------------------------------------------------------------------

with Interfaces;
with Util.Encoders.MLKEM.Ring;
with Util.Encoders.SHA3;

package body Util.Encoders.MLKEM is

   use type Interfaces.Unsigned_32;
   use type Interfaces.Unsigned_64;

   subtype Byte is Ada.Streams.Stream_Element;
   subtype Byte32 is Ada.Streams.Stream_Element_Array (1 .. 32);

   use Util.Encoders.MLKEM.Ring;

   --  Index helpers (Stream_Element_Array indices are Stream_Element_Offset).
   function Idx (A : in Ada.Streams.Stream_Element_Array; I : in Natural)
               return Ada.Streams.Stream_Element_Offset is
     (A'First + Ada.Streams.Stream_Element_Offset (I));

   function Last_Idx (A : in Ada.Streams.Stream_Element_Array; I : in Natural)
                    return Ada.Streams.Stream_Element_Offset is
     (A'Last - Ada.Streams.Stream_Element_Offset (I));
   procedure Add_In (A : in out Poly; B : in Poly);
   procedure KeyGen (D   : in Byte32;
                     Z   : in Byte32;
                     Key : out Private_Key);
   procedure KPKE_Decrypt (Dk_PKE : in Ada.Streams.Stream_Element_Array;
                          Ct     : in Ada.Streams.Stream_Element_Array;
                          M      : out Byte32);
   procedure KPKE_Encrypt (Ek_PKE : in Ada.Streams.Stream_Element_Array;
                           M      : in Byte32;
                           R      : in Byte32;
                           Ct     : out Ada.Streams.Stream_Element_Array);

   --  K-PKE.KeyGen (FIPS 203, Algorithm 13?): returns (dk_PKE, ek_PKE).
   procedure KPKE_KeyGen (D      : in Byte32;
                          Dk_PKE : out Ada.Streams.Stream_Element_Array;
                          Ek_PKE : out Ada.Streams.Stream_Element_Array);

   --  SampleNTT(B): B is 34 bytes (rho || j || i); sample a polynomial in NTT
   --  domain using the SHAKE-128 XOF with rejection sampling.
   function Sample_NTT (B : in Ada.Streams.Stream_Element_Array) return Poly;

   --  H(S) = SHA3-256(S).
   procedure H (S : in Ada.Streams.Stream_Element_Array;
                R : out Byte32);

   --  G(S) = SHA3-512(S), split into two 32-byte halves.
   procedure G (S  : in Ada.Streams.Stream_Element_Array;
                R1 : out Byte32;
                R2 : out Byte32);

   --  J(S) = KDF(K, L) = SHAKE-256(S, 32) / SHAKE-256(K || L, 32).
   procedure J (S : in Ada.Streams.Stream_Element_Array;
                R : out Byte32);

   --  ByteDecode_d(B): unpack 32*d bytes into a polynomial of 256 d-bit values.
   procedure Byte_Decode (B : in Ada.Streams.Stream_Element_Array;
                          D : in Positive;
                          F : out Poly);

   --  ByteEncode_d(F): pack the 256 coefficients of F as d-bit values in a
   --  little-endian bit stream (32*d bytes).
   procedure Byte_Encode (F : in Poly;
                          D : in Positive;
                          R : out Ada.Streams.Stream_Element_Array);

   --  ML-KEM-768 parameters (FIPS 203, Table 1).
   K    : constant := 3;   --  matrix dimension
   ETA1 : constant := 2;     --  CBD parameter for s and e
   ETA2 : constant := 2;     --  CBD parameter for r, e1 and e2
   DU   : constant := 10;    --  compression of the u polynomials
   DV   : constant := 4;    --  compression of the v polynomial

   DK_PKE_Size : constant := 384 * K;        --  1152
   EK_PKE_Size : constant := 384 * K + 32;     --  1184

   --  A := A + B (in place).
   procedure Add_In (A : in out Poly; B : in Poly) is
      T : Poly;
   begin
      Add (A, B, T);
      A := T;
   end Add_In;

   type Poly_Vec is array (0 .. K - 1) of Poly;
   type Poly_Matrix is array (0 .. K - 1, 0 .. K - 1) of Poly;

   --  Expand the matrix A_hat (in NTT domain) from rho: A_hat[i][j] = SampleNTT(rho || j || i).
   procedure Gen_Matrix (Rho : in Byte32;
                         A   : out Poly_Matrix);

   --  SamplePolyCBD_eta(B): B is 33 bytes (sigma || b); sample a polynomial
   --  with the centered binomial distribution using the SHAKE-256 PRF.
   function Sample_Poly_CBD (Eta  : in Positive;
                             B    : in Ada.Streams.Stream_Element_Array) return Poly;

   --  Decompress_d(y) = round(q / 2^d * y) (FIPS 203).
   function Decompress (Y : in Interfaces.Unsigned_32;
                        D : in Positive) return Interfaces.Unsigned_32;

   --  Compress_d(x) = round(2^d / q * x) mod 2^d (FIPS 203, Section 4.2.3? no: 4.2.2?).
   function Compress (X : in Interfaces.Unsigned_32;
                       D : in Positive) return Interfaces.Unsigned_32;

   --  ====================== Hash functions (FIPS 203, Section 4) ======================

   --  H(S) = SHA3-256(S).
   procedure H (S : in Ada.Streams.Stream_Element_Array;
                R : out Byte32) is
   begin
      Util.Encoders.SHA3.Hash (Util.Encoders.SHA3.SHA3_256, S, R);
   end H;

   --  G(S) = SHA3-512(S), split into two 32-byte halves.
   procedure G (S  : in Ada.Streams.Stream_Element_Array;
                R1 : out Byte32;
                R2 : out Byte32) is
      H64 : Ada.Streams.Stream_Element_Array (1 .. 64);
   begin
      Util.Encoders.SHA3.Hash (Util.Encoders.SHA3.SHA3_512, S, H64);
      R1 := H64 (1 .. 32);
      R2 := H64 (33 .. 64);
   end G;

   --  J(S) = KDF(K, L) = SHAKE-256(S, 32) / SHAKE-256(K || L, 32).
   procedure J (S : in Ada.Streams.Stream_Element_Array;
                R : out Byte32) is
   begin
      Util.Encoders.SHA3.Hash (Util.Encoders.SHA3.SHAKE_256, S, R);
   end J;

   --  ====================== Bit packing (FIPS 203, Section 4.2) ======================

   --  ByteEncode_d(F): pack the 256 coefficients of F as d-bit values in a
   --  little-endian bit stream (32*d bytes).
   procedure Byte_Encode (F : in Poly;
                          D : in Positive;
                          R : out Ada.Streams.Stream_Element_Array) is
      use Interfaces;
   begin
      R := [others => 0];
      for I in 0 .. N - 1 loop
         declare
            V : constant Unsigned_32 := F (I);
         begin
            for B in 0 .. D - 1 loop
               if (V / (2 ** B)) mod 2 = 1 then
                  declare
                     P : constant Natural := I * D + B;
                  begin
                     R (Idx (R, P / 8)) := R (Idx (R, P / 8))
                       or Byte (2 ** (P mod 8));
                  end;
               end if;
            end loop;
         end;
      end loop;
   end Byte_Encode;

   --  ByteDecode_d(B): unpack 32*d bytes into a polynomial of 256 d-bit values.
   procedure Byte_Decode (B : in Ada.Streams.Stream_Element_Array;
                          D : in Positive;
                          F : out Poly) is
      use Interfaces;
   begin
      for I in 0 .. N - 1 loop
         declare
            V : Unsigned_32 := 0;
         begin
            for Bt in 0 .. D - 1 loop
               declare
                  P : constant Natural := I * D + Bt;
               begin
                  if (B (Idx (B, P / 8))
                      / (2 ** (P mod 8))) mod 2 = 1
                  then
                     V := V + 2 ** Bt;
                  end if;
               end;
            end loop;
            F (I) := V mod Q;
         end;
      end loop;
   end Byte_Decode;

   --  Compress_d(x) = round(2^d / q * x) mod 2^d (FIPS 203, Section 4.2.3? no: 4.2.2?).
   function Compress (X : in Interfaces.Unsigned_32;
                       D : in Positive) return Interfaces.Unsigned_32 is
      use Interfaces;
      V : constant Unsigned_64 := Shift_Left (Unsigned_64 (X), D) + Unsigned_64 (Q / 2);
   begin
      return Unsigned_32 ((V / Unsigned_64 (Q)) mod (2 ** D));
   end Compress;

   --  Decompress_d(y) = round(q / 2^d * y) (FIPS 203).
   function Decompress (Y : in Interfaces.Unsigned_32;
                        D : in Positive) return Interfaces.Unsigned_32 is
      use Interfaces;
      V : constant Unsigned_64 := Unsigned_64 (Q) * Unsigned_64 (Y) + 2 ** (D - 1);
   begin
      return Interfaces.Unsigned_32 (Shift_Right (V, D));
   end Decompress;

   --  ====================== Sampling (FIPS 203, Section 4.3) ======================

   --  SampleNTT(B): B is 34 bytes (rho || j || i); sample a polynomial in NTT
   --  domain using the SHAKE-128 XOF with rejection sampling.
   function Sample_NTT (B : in Ada.Streams.Stream_Element_Array) return Poly is
      Ctx : Util.Encoders.SHA3.Context (Util.Encoders.SHA3.SHAKE_128);
      R   : Poly;
      N_Coeff : Natural := 0;
   begin
      Util.Encoders.SHA3.Update (Ctx, B);
      Util.Encoders.SHA3.Finish (Ctx);
      while N_Coeff < N loop
         declare
            Buf : Ada.Streams.Stream_Element_Array (1 .. 3);
            C0, C1 : Interfaces.Unsigned_32;
         begin
            Util.Encoders.SHA3.Squeeze (Ctx, Buf);
            C0 := Interfaces.Unsigned_32 (Buf (1))
              + 256 * (Interfaces.Unsigned_32 (Buf (2)) mod 16);
            C1 := Interfaces.Unsigned_32 (Buf (2)) / 16
              + 16 * Interfaces.Unsigned_32 (Buf (3));
            if C0 < Q and then N_Coeff < N then
               R (N_Coeff) := C0;
               N_Coeff := N_Coeff + 1;
            end if;
            if C1 < Q and then N_Coeff < N then
               R (N_Coeff) := C1;
               N_Coeff := N_Coeff + 1;
            end if;
         end;
      end loop;
      return R;
   end Sample_NTT;

   --  SamplePolyCBD_eta(B): B is 33 bytes (sigma || b); sample a polynomial
   --  with the centered binomial distribution using the SHAKE-256 PRF.
   function Sample_Poly_CBD (Eta  : in Positive;
                             B    : in Ada.Streams.Stream_Element_Array) return Poly is
      Buf : Ada.Streams.Stream_Element_Array (1 .. Ada.Streams.Stream_Element_Offset (64 * Eta));
      R   : Poly;
   begin
      Util.Encoders.SHA3.Hash (Util.Encoders.SHA3.SHAKE_256, B, Buf);
      for I in 0 .. N - 1 loop
         declare
            use Interfaces;
            X, Y : Unsigned_32 := 0;
         begin
            for J in 0 .. Eta - 1 loop
               declare
                  Bit1 : constant Natural := 2 * I * Eta + J;
                  Bit2 : constant Natural := 2 * I * Eta + Eta + J;
               begin
                  if (Unsigned_32 (Buf (Idx (Buf, Bit1 / 8))) / (2 ** (Bit1 mod 8))) mod 2 = 1 then
                     X := X + 1;
                  end if;
                  if (Unsigned_32 (Buf (Idx (Buf, Bit2 / 8))) / (2 ** (Bit2 mod 8))) mod 2 = 1 then
                     Y := Y + 1;
                  end if;
               end;
            end loop;
            R (I) := (X + Q - Y) mod Q;
         end;
      end loop;
      return R;
   end Sample_Poly_CBD;

   --  ====================== K-PKE (FIPS 203, Section 5) ======================

   --  Expand the matrix A_hat (in NTT domain) from rho: A_hat[i][j] = SampleNTT(rho || j || i).
   procedure Gen_Matrix (Rho : in Byte32;
                         A   : out Poly_Matrix) is
   begin
      for I in 0 .. K - 1 loop
         for J in 0 .. K - 1 loop
            A (I, J) := Sample_NTT (Rho & [Byte (J), Byte (I)]);
         end loop;
      end loop;
   end Gen_Matrix;

   --  K-PKE.KeyGen (FIPS 203, Algorithm 13?): returns (dk_PKE, ek_PKE).
   procedure KPKE_KeyGen (D      : in Byte32;
                          Dk_PKE : out Ada.Streams.Stream_Element_Array;
                          Ek_PKE : out Ada.Streams.Stream_Element_Array) is
      Rho, Sigma : Byte32;
      A  : Poly_Matrix;
      S_Hat, E_Hat, T_Hat : Poly_Vec;
      Dk : Ada.Streams.Stream_Element_Array (1 .. DK_PKE_Size) := [others => 0];
      Ek : Ada.Streams.Stream_Element_Array (1 .. EK_PKE_Size) := [others => 0];
   begin
      G (D, Rho, Sigma);
      Gen_Matrix (Rho, A);
      for I in 0 .. K - 1 loop
         S_Hat (I) := Sample_Poly_CBD (ETA1, Sigma & [Byte (I)]);
         E_Hat (I) := Sample_Poly_CBD (ETA1, Sigma & [Byte (K + I)]);
         NTT (S_Hat (I));
         NTT (E_Hat (I));
      end loop;
      --  t_hat = A_hat (*) s_hat + e_hat (all in NTT domain); the public key
      --  packs t_hat, the private key packs s_hat.
      for I in 0 .. K - 1 loop
         T_Hat (I) := [others => 0];
         for J in 0 .. K - 1 loop
            declare
               P : Poly;
            begin
               Multiply_NTTs (A (I, J), S_Hat (J), P);
               Add_In (T_Hat (I), P);
            end;
         end loop;
         Add_In (T_Hat (I), E_Hat (I));
      end loop;
      --  ek_PKE = ByteEncode(t_hat) || rho; dk_PKE = ByteEncode(s_hat).
      for I in 0 .. K - 1 loop
         Byte_Encode (T_Hat (I), 12, Ek (Idx (Ek, 384 * I) .. Idx (Ek, 384 * I + 383)));
         Byte_Encode (S_Hat (I), 12, Dk (Idx (Dk, 384 * I) .. Idx (Dk, 384 * I + 383)));
      end loop;
      Ek (Last_Idx (Ek, 31) .. Ek'Last) := Rho;
      Dk_PKE := Dk;
      Ek_PKE := Ek;
   end KPKE_KeyGen;

   --  K-PKE.Encrypt (FIPS 203): encrypt the 32-byte message M with randomness R
   --  under the encapsulation key Ek_PKE; returns the ciphertext.
   procedure KPKE_Encrypt (Ek_PKE : in Ada.Streams.Stream_Element_Array;
                           M      : in Byte32;
                           R      : in Byte32;
                           Ct     : out Ada.Streams.Stream_Element_Array) is
      Rho : Byte32;
      A  : Poly_Matrix;
      T_Hat, R_Vec, R_Hat, E1, U : Poly_Vec;
      E2, V, W : Poly;
      Mp : Poly;
      C  : Ada.Streams.Stream_Element_Array (1 .. 32 * (DU * K + DV)) := [others => 0];
   begin
      Rho := Ek_PKE (Last_Idx (Ek_PKE, 31) .. Ek_PKE'Last);
      Gen_Matrix (Rho, A);
      for I in 0 .. K - 1 loop
         Byte_Decode (Ek_PKE (Idx (Ek_PKE, 384 * I) .. Idx (Ek_PKE, 384 * I + 383)),
                      12, T_Hat (I));
         R_Vec (I) := Sample_Poly_CBD (ETA1, R & [Byte (I)]);
         E1 (I)    := Sample_Poly_CBD (ETA2, R & [Byte (K + I)]);
         NTT (R_Vec (I));
         R_Hat (I) := R_Vec (I);
      end loop;
      E2 := Sample_Poly_CBD (ETA2, R & [Byte (2 * K)]);
      --  u = InvNTT(A_hat^T (*) r_hat) + e1.
      for I in 0 .. K - 1 loop
         U (I) := [others => 0];
         for J in 0 .. K - 1 loop
            declare
               P : Poly;
            begin
               Multiply_NTTs (A (J, I), R_Hat (J), P);
               Add_In (U (I), P);
            end;
         end loop;
         Inv_NTT (U (I));
         Add_In (U (I), E1 (I));
      end loop;
      --  v = InvNTT(t_hat^T (*) r_hat) + e2 + Decompress_1(ByteDecode_1(m)).
      W := [others => 0];
      for I in 0 .. K - 1 loop
         declare
            P : Poly;
         begin
            Multiply_NTTs (T_Hat (I), R_Hat (I), P);
            Add_In (W, P);
         end;
      end loop;
      Inv_NTT (W);
      Add (W, E2, V);
      Byte_Decode (M, 1, Mp);
      for I in 0 .. N - 1 loop
         V (I) := Add_Mod (V (I), Decompress (Mp (I), 1));
      end loop;
      --  c = ByteEncode_du(Compress_du(u)) || ByteEncode_dv(Compress_dv(v)).
      for I in 0 .. K - 1 loop
         declare
            Cu : Poly;
         begin
            for J in 0 .. N - 1 loop
               Cu (J) := Compress (U (I) (J), DU);
            end loop;
            Byte_Encode (Cu, DU, C (Idx (C, 32 * DU * I) .. Idx (C, 32 * DU * I + 32 * DU - 1)));
         end;
      end loop;
      declare
         Cv : Poly;
      begin
         for J in 0 .. N - 1 loop
            Cv (J) := Compress (V (J), DV);
         end loop;
         Byte_Encode (Cv, DV, C (Last_Idx (C, 32 * DV - 1) .. C'Last));
         Ct := C;
      end;
   end KPKE_Encrypt;

   --  K-PKE.Decrypt (FIPS 203): decrypt the ciphertext with dk_PKE, returns the
   --  32-byte message.
   procedure KPKE_Decrypt (Dk_PKE : in Ada.Streams.Stream_Element_Array;
                          Ct     : in Ada.Streams.Stream_Element_Array;
                          M      : out Byte32) is
      S_Hat, U : Poly_Vec;
      V, W : Poly;
   begin
      for I in 0 .. K - 1 loop
         Byte_Decode (Dk_PKE (Idx (Dk_PKE, 384 * I) .. Idx (Dk_PKE, 384 * I + 383)),
                      12, S_Hat (I));
      end loop;
      for I in 0 .. K - 1 loop
         declare
            Bu : Poly;
         begin
            Byte_Decode (Ct (Idx (Ct, 32 * DU * I) .. Idx (Ct, 32 * DU * I + 32 * DU - 1)),
                         DU, Bu);
            for J in 0 .. N - 1 loop
               U (I) (J) := Decompress (Bu (J), DU);
            end loop;
            NTT (U (I));
         end;
      end loop;
      declare
         Bv : Poly;
      begin
         Byte_Decode (Ct (Last_Idx (Ct, 32 * DV - 1) .. Ct'Last), DV, Bv);
         for J in 0 .. N - 1 loop
            V (J) := Decompress (Bv (J), DV);
         end loop;
      end;
      --  w = v - InvNTT(s_hat^T (*) NTT(u)).
      W := [others => 0];
      for I in 0 .. K - 1 loop
         declare
            P : Poly;
         begin
            Multiply_NTTs (S_Hat (I), U (I), P);
            Add_In (W, P);
         end;
      end loop;
      Inv_NTT (W);
      declare
         T : Poly;
      begin
         Sub (V, W, T);
         W := T;
      end;
      --  m = ByteEncode_1(Compress_1(w)).
      declare
         B : Ada.Streams.Stream_Element_Array (1 .. 32);
         Cw : Poly;
      begin
         for J in 0 .. N - 1 loop
            Cw (J) := Compress (W (J), 1);
         end loop;
         Byte_Encode (Cw, 1, B);
         M := B;
      end;
   end KPKE_Decrypt;

   --  ====================== ML-KEM (FIPS 203, Section 6) ======================

   --  ML-KEM.KeyGen (FIPS 203, Algorithm 16): dk = dk_PKE || ek_PKE || H(ek_PKE) || z.
   procedure KeyGen (D   : in Byte32;
                     Z   : in Byte32;
                     Key : out Private_Key) is
      Dk_PKE : Ada.Streams.Stream_Element_Array (1 .. DK_PKE_Size);
      Ek_PKE : Ada.Streams.Stream_Element_Array (1 .. EK_PKE_Size);
      H_Ek   : Byte32;
   begin
      KPKE_KeyGen (D, Dk_PKE, Ek_PKE);
      H (Ek_PKE, H_Ek);
      Key.Secret := Dk_PKE & Ek_PKE & H_Ek & Z;
   end KeyGen;

   procedure Create_Private_Key (Gen : in out Util.Encoders.Random.Generator'Class;
                                 Key : out Private_Key) is
      D, Z : Byte32;
   begin
      Util.Encoders.Random.Generate (Gen, D);
      Util.Encoders.Random.Generate (Gen, Z);
      KeyGen (D, Z, Key);
   end Create_Private_Key;

   procedure Create_Private_Key (Seed : in Ada.Streams.Stream_Element_Array;
                                 Key  : out Private_Key) is
   begin
      KeyGen (Seed, [others => 0], Key);
   end Create_Private_Key;

   procedure Create_Private_Key (Seed : in Ada.Streams.Stream_Element_Array;
                                 Z    : in Ada.Streams.Stream_Element_Array;
                                 Key  : out Private_Key) is
   begin
      KeyGen (Seed, Z, Key);
   end Create_Private_Key;

   function Get_Public_Key (Key : in Private_Key) return Public_Key is
   begin
      return R : Public_Key do
         R := Key.Secret (DK_PKE_Size + 1 .. DK_PKE_Size + EK_PKE_Size);
      end return;
   end Get_Public_Key;

   function Load_Private_Key (Data : in Ada.Streams.Stream_Element_Array) return Private_Key is
   begin
      if Data'Length /= ML_KEM_768_Private_Key_Size then
         raise Encoding_Error with "Invalid ML-KEM private key length";
      end if;
      return Key : Private_Key do
         Key.Secret := Data;
      end return;
   end Load_Private_Key;

   function Save_Private_Key (Key : in Private_Key)
     return Ada.Streams.Stream_Element_Array is
   begin
      return Key.Secret;
   end Save_Private_Key;

   procedure Encaps (Pub : in Public_Key;
                     Gen : in out Util.Encoders.Random.Generator'Class;
                     Shared : out Shared_Secret;
                     Ct     : out Ciphertext) is
      M : Byte32;
   begin
      Util.Encoders.Random.Generate (Gen, M);
      Encaps (Pub, M, Shared, Ct);
   end Encaps;

   --  ML-KEM.Encaps (FIPS 203, Algorithm 17? no: 18?):
   --  (K, r) = G(m || H(ek)); c = K-PKE.Encrypt(ek, m, r).
   procedure Encaps (Pub     : in Public_Key;
                     Message : in Ada.Streams.Stream_Element_Array;
                     Shared  : out Shared_Secret;
                     Ct      : out Ciphertext) is
      H_Ek : Byte32;
      K, R : Byte32;
   begin
      H (Pub, H_Ek);
      G (Message & H_Ek, K, R);
      KPKE_Encrypt (Pub, Message, R, Ct);
      Shared := K;
   end Encaps;

   --  ML-KEM.Decaps (FIPS 203, Algorithm 18): recompute m', re-encrypt and compare
   --  (implicit rejection: K = KDF(K' || H(c)) when c' /= c).
   function Decaps (Key : in Private_Key;
                    Ct  : in Ada.Streams.Stream_Element_Array) return Shared_Secret is
      Dk_PKE : Ada.Streams.Stream_Element_Array (1 .. DK_PKE_Size);
      Ek_PKE : Ada.Streams.Stream_Element_Array (1 .. EK_PKE_Size);
      H_Ek, H_Ct : Byte32;
      M_Prime : Byte32;
      K_Prime, R_Prime : Byte32;
      Ct_Prime : Ada.Streams.Stream_Element_Array (1 .. Ct'Length);
   begin
      if Ct'Length /= ML_KEM_768_Ciphertext_Size then
         raise Encoding_Error with "Invalid ML-KEM ciphertext length";
      end if;
      Dk_PKE := Key.Secret (1 .. DK_PKE_Size);
      Ek_PKE := Key.Secret (DK_PKE_Size + 1 .. DK_PKE_Size + EK_PKE_Size);
      H_Ek   := Key.Secret (DK_PKE_Size + EK_PKE_Size + 1 .. DK_PKE_Size + EK_PKE_Size + 32);
      KPKE_Decrypt (Dk_PKE, Ct, M_Prime);
      G (M_Prime & H_Ek, K_Prime, R_Prime);
      KPKE_Encrypt (Ek_PKE, M_Prime, R_Prime, Ct_Prime);
      if Ct_Prime = Ct then
         return K_Prime;
      else
         H (Ct, H_Ct);
         declare
            K_Bar : Byte32;
         begin
            J (K_Prime & H_Ct, K_Bar);
            return K_Bar;
         end;
      end if;
   end Decaps;

   --  ====================== Parameter set sizes ======================

   function K_Of (Set : in Parameter_Set) return Positive is
     (case Set is
         when ML_KEM_512   => 2,
         when ML_KEM_768   => 3,
         when ML_KEM_1024  => 4);

   function Public_Key_Size (Set : in Parameter_Set) return Positive is
     (384 * K_Of (Set) + 32);

   function Private_Key_Size (Set : in Parameter_Set) return Positive is
     (768 * K_Of (Set) + 96);

   function Ciphertext_Size (Set : in Parameter_Set) return Positive is
   begin
      case Set is
         when ML_KEM_512   => return 32 * (10 * 2 + 4);
         when ML_KEM_768   => return 32 * (10 * 3 + 4);
         when ML_KEM_1024  => return 32 * (11 * 4 + 5);
      end case;
   end Ciphertext_Size;

end Util.Encoders.MLKEM;
