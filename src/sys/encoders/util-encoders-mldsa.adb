-----------------------------------------------------------------------
--  util-encoders-mldsa -- ML-DSA digital signature (FIPS 204) in pure Ada
--  Copyright (C) 2026 Stephane Carrez
--  Written by Stephane Carrez (Stephane.Carrez@gmail.com)
--  SPDX-License-Identifier: Apache-2.0
-----------------------------------------------------------------------
with Interfaces;
with Util.Encoders.SHA3;
with Util.Encoders.MLDSA.Ring;

package body Util.Encoders.MLDSA is

   use type Interfaces.Unsigned_16;
   use type Interfaces.Unsigned_32;
   use type Interfaces.Unsigned_64;

   --  ==================== ML-DSA-44 parameters (FIPS 204, Table 2) ====================
   K       : constant := 4;                    --  rows of the matrix A
   L       : constant := 4;                    --  columns of the matrix A
   D       : constant := 13;                   --  power2round exponent
   ETA     : constant := 2;                    --  secret key coefficient bound
   TAU     : constant := 39;                   --  Hamming weight of the challenge
   BETA    : constant := 78;                   --  BETA = TAU * ETA
   GAMMA1  : constant := 2 ** 17;              --  131072
   GAMMA2  : constant Natural := (Integer (Ring.Q) - 1) / 88;    --  95232
   OMEGA   : constant := 80;                   --  max number of hints
   CTILDEBYTES : constant := 32;
   SEEDBYTES   : constant := 32;
   CRHBYTES    : constant := 64;
   TRBYTES     : constant := 64;
   RNDBYTES    : constant := 32;

   POLYETA_PACKEDBYTES : constant := 96;       --  3 bits per coefficient
   POLYT0_PACKEDBYTES  : constant := 416;      --  13 bits per coefficient
   POLYT1_PACKEDBYTES  : constant := 320;      --  10 bits per coefficient
   POLYZ_PACKEDBYTES   : constant := 576;      --  18 bits per coefficient
   POLYW1_PACKEDBYTES  : constant := 192;      --  6 bits per coefficient

   --  ==================== Sizes (FIPS 204, Table 2) ====================

   function Public_Key_Size (Set : in Parameter_Set) return Positive is
   begin
      case Set is
         when ML_DSA_44 => return ML_DSA_44_Public_Key_Size;
         when ML_DSA_65 => return 1952;
         when ML_DSA_87 => return 2592;
      end case;
   end Public_Key_Size;

   function Private_Key_Size (Set : in Parameter_Set) return Positive is
   begin
      case Set is
         when ML_DSA_44 => return ML_DSA_44_Private_Key_Size;
         when ML_DSA_65 => return 4032;
         when ML_DSA_87 => return 4896;
      end case;
   end Private_Key_Size;

   function Signature_Size (Set : in Parameter_Set) return Positive is
   begin
      case Set is
         when ML_DSA_44 => return ML_DSA_44_Signature_Size;
         when ML_DSA_65 => return 3309;
         when ML_DSA_87 => return 4627;
      end case;
   end Signature_Size;

   subtype Poly is Ring.Poly;

   type PolyVec_L is array (0 .. L - 1) of Poly;
   type PolyVec_K is array (0 .. K - 1) of Poly;

   --  The matrix A with K rows and L columns, in NTT representation.
   type Matrix is array (0 .. K - 1, 0 .. L - 1) of Poly;

   subtype Seed_Array  is Stream_Element_Array (1 .. SEEDBYTES);
   subtype Crh_Array   is Stream_Element_Array (1 .. CRHBYTES);
   subtype Tr_Array    is Stream_Element_Array (1 .. TRBYTES);
   subtype Ctilde_Array is Stream_Element_Array (1 .. CTILDEBYTES);

   --  ------------------------------
   --  Return the centered (signed) representative of A in ]-q/2, q/2].
   --  ------------------------------
   --  Forward declarations of the internal subprograms.
   function Centered (A : in Interfaces.Unsigned_32) return Integer;

   function To_Mod (A : in Integer) return Interfaces.Unsigned_32;

   function To_Byte (V : in Integer) return Stream_Element;

   procedure Stream128_Init (C     : in out SHA3.Context;
                             Seed  : in     Stream_Element_Array;
                             Nonce : in     Interfaces.Unsigned_16);

   procedure Stream256_Init (C     : in out SHA3.Context;
                             Seed  : in     Stream_Element_Array;
                             Nonce : in     Interfaces.Unsigned_16);

   procedure Crh (Data : in Stream_Element_Array; Output : out Crh_Array);

   procedure Compute_Mu (Tr      : in  Tr_Array;
                         Message : in  Stream_Element_Array;
                         Mu      : out Crh_Array);

   procedure Sample_Uniform (P     : out Poly;
                             Seed  : in  Stream_Element_Array;
                             Nonce : in  Interfaces.Unsigned_16);

   procedure Sample_Eta (P     : out Poly;
                         Seed  : in  Stream_Element_Array;
                         Nonce : in  Interfaces.Unsigned_16);

   procedure Sample_Gamma1 (P     : out Poly;
                            Seed  : in  Stream_Element_Array;
                            Nonce : in  Interfaces.Unsigned_16);

   procedure Sample_In_Ball (C     : out Poly;
                             Ctil : in  Stream_Element_Array);

   procedure Polyeta_Pack (R : out Stream_Element_Array; A : in Poly);

   procedure Polyeta_Unpack (R : out Poly; A : in Stream_Element_Array);

   procedure Polyt1_Pack (R : out Stream_Element_Array; A : in Poly);

   procedure Polyt1_Unpack (R : out Poly; A : in Stream_Element_Array);

   procedure Polyt0_Pack (R : out Stream_Element_Array; A : in Poly);

   procedure Polyt0_Unpack (R : out Poly; A : in Stream_Element_Array);

   procedure Polyz_Pack (R : out Stream_Element_Array; A : in Poly);

   procedure Polyz_Unpack (R : out Poly; A : in Stream_Element_Array);

   procedure Polyw1_Pack (R : out Stream_Element_Array; A : in Poly);

   procedure Power2Round (A  : in  Interfaces.Unsigned_32;
                          A1 : out Interfaces.Unsigned_32;
                          A0 : out Integer);

   procedure Decompose (A  : in  Interfaces.Unsigned_32;
                        A1 : out Interfaces.Unsigned_32;
                        A0 : out Integer);

   function Make_Hint (A0, A1 : in Integer) return Natural;

   function Use_Hint (A    : in  Interfaces.Unsigned_32;
                      Hint : in  Natural) return Interfaces.Unsigned_32;

   function ChkNorm (A : in Poly; B : in Natural) return Boolean;

   function ChkNorm (V : in PolyVec_L; B : in Natural) return Boolean;

   function ChkNorm (V : in PolyVec_K; B : in Natural) return Boolean;

   function Poly_Add (A, B : in Poly) return Poly;

   function Poly_Sub (A, B : in Poly) return Poly;

   procedure VecL_Add (V : in out PolyVec_L; U : in PolyVec_L);

   procedure VecK_Add (V : in out PolyVec_K; U : in PolyVec_K);

   procedure VecK_Sub (V : in out PolyVec_K; U : in PolyVec_K);

   procedure VecL_NTT (V : in out PolyVec_L);

   procedure VecK_NTT (V : in out PolyVec_K);

   procedure VecL_Inv_NTT (V : in out PolyVec_L);

   procedure VecK_Inv_NTT (V : in out PolyVec_K);

   procedure VecL_Pointwise (R : out PolyVec_L; A : in Poly; V : in PolyVec_L);

   procedure VecK_Pointwise (R : out PolyVec_K; A : in Poly; V : in PolyVec_K);

   procedure Matrix_Pointwise (T   : out PolyVec_K;
                               Mat : in  Matrix;
                               V   : in  PolyVec_L);

   procedure Matrix_Expand (Mat : out Matrix; Rho : in Stream_Element_Array);

   procedure Sample_S1_S2 (S1       : out PolyVec_L;
                           S2       : out PolyVec_K;
                           RhoPrime : in  Stream_Element_Array);

   procedure Sample_Y (Y     : out PolyVec_L;
                       RhoPrime : in  Stream_Element_Array;
                       Nonce : in  Interfaces.Unsigned_16);

   procedure VecK_ShiftL (V : in out PolyVec_K);

   procedure VecK_Power2Round (V : in out PolyVec_K; V0 : out PolyVec_K);

   procedure VecK_Decompose (V1, V0 : out PolyVec_K; V : in PolyVec_K);

   function VecK_Make_Hint (H : out PolyVec_K; V0, V1 : in PolyVec_K) return Natural;

   procedure VecK_Use_Hint (W : in out PolyVec_K; H : in PolyVec_K);

   procedure Pack_Pk (Pk : out Public_Key; Rho : in Stream_Element_Array; T1 : in PolyVec_K);

   procedure Unpack_Pk (Pk : in Public_Key; Rho : out Seed_Array; T1 : out PolyVec_K);

   procedure Pack_Sk (Sk  : out Private_Key;
                      Rho : in  Stream_Element_Array;
                      Key : in  Stream_Element_Array;
                      Tr  : in  Stream_Element_Array;
                      T0  : in  PolyVec_K;
                      S1  : in  PolyVec_L;
                      S2  : in  PolyVec_K);

   procedure Unpack_Sk (Sk  : in  Private_Key;
                        Rho : out Seed_Array;
                        Key : out Seed_Array;
                        Tr  : out Tr_Array;
                        T0  : out PolyVec_K;
                        S1  : out PolyVec_L;
                        S2  : out PolyVec_K);

   procedure Pack_Sig (Sig  : out Signature;
                       Ctil : in  Stream_Element_Array;
                       Z    : in  PolyVec_L;
                       H    : in  PolyVec_K);

   function Unpack_Sig (Sig  : in  Stream_Element_Array;
                        Ctil : out Ctilde_Array;
                        Z    : out PolyVec_L;
                        H    : out PolyVec_K) return Boolean;

   procedure KeyGen (Seed : in  Stream_Element_Array;
                     Pk   : out Public_Key;
                     Sk   : out Private_Key);

   function Sign_Internal (Sk      : in  Private_Key;
                           Message : in  Stream_Element_Array;
                           Rnd     : in  Stream_Element_Array) return Signature;

   function Verify_Internal (Pk      : in  Public_Key;
                             Message : in  Stream_Element_Array;
                             Sig     : in  Stream_Element_Array) return Boolean;

   function Centered (A : in Interfaces.Unsigned_32) return Integer is
     (if A > Ring.Q / 2 then Integer (A) - Integer (Ring.Q) else Integer (A));

   --  ------------------------------
   --  Return A mod q in [0, q).
   --  ------------------------------
   function To_Mod (A : in Integer) return Interfaces.Unsigned_32 is
     (Interfaces.Unsigned_32 (A mod Integer (Ring.Q)));

   --  ------------------------------
   --  Convert a value to a stream element byte (mod 256): the conversion of
   --  an Integer to `Stream_Element` is a range check, so reduce explicitly.
   --  ------------------------------
   function To_Byte (V : in Integer) return Stream_Element is
     (Stream_Element (V mod 256));

   --  ------------------------------
   --  Initialize a SHAKE-128 stream with seed || nonce (nonce as 2 bytes,
   --  little-endian).
   --  ------------------------------
   procedure Stream128_Init (C     : in out SHA3.Context;
                             Seed  : in     Stream_Element_Array;
                             Nonce : in     Interfaces.Unsigned_16) is
      N : constant Stream_Element_Array (1 .. 2)
        := [1 => Stream_Element (Nonce and 16#FF#),
            2 => Stream_Element (Interfaces.Shift_Right (Nonce, 8))];
   begin
      C.Update (Seed);
      C.Update (N);
      C.Finish;
   end Stream128_Init;

   --  ------------------------------
   --  Initialize a SHAKE-256 stream with seed || nonce (nonce as 2 bytes,
   --  little-endian).
   --  ------------------------------
   procedure Stream256_Init (C     : in out SHA3.Context;
                             Seed  : in     Stream_Element_Array;
                             Nonce : in     Interfaces.Unsigned_16) is
      N : constant Stream_Element_Array (1 .. 2)
        := [1 => Stream_Element (Nonce and 16#FF#),
            2 => Stream_Element (Interfaces.Shift_Right (Nonce, 8))];
   begin
      C.Update (Seed);
      C.Update (N);
      C.Finish;
   end Stream256_Init;

   --  ------------------------------
   --  CRH: SHAKE-256 with a 64-byte output (used for tr, mu and rhoprime).
   --  ------------------------------
   procedure Crh (Data : in Stream_Element_Array; Output : out Crh_Array) is
   begin
      SHA3.Hash (SHA3.SHAKE_256, Data, Output);
   end Crh;

   --  ------------------------------
   --  Compute mu = CRH(tr || 0x00 || 0x00 || M): the FIPS 204 message
   --  representative with an empty context string (ctx = "").
   --  ------------------------------
   procedure Compute_Mu (Tr      : in  Tr_Array;
                         Message : in  Stream_Element_Array;
                         Mu      : out Crh_Array) is
      Buf : Stream_Element_Array (1 .. TRBYTES + 2 + Message'Length);
   begin
      Buf (1 .. TRBYTES) := Tr;
      Buf (TRBYTES + 1) := 0;
      Buf (TRBYTES + 2) := 0;
      Buf (TRBYTES + 3 .. Buf'Last) := Message;
      Crh (Buf, Mu);
   end Compute_Mu;

   --  ==================== Sampling ====================

   --  ------------------------------
   --  RejNTTPoly (FIPS 204, Algorithm 15): sample a polynomial with uniform
   --  coefficients in [0, q) from the SHAKE-128 stream seed || nonce.
   --  The result is in NTT representation (it is used directly as a matrix
   --  entry of A).
   --  ------------------------------
   procedure Sample_Uniform (P     : out Poly;
                             Seed  : in  Stream_Element_Array;
                             Nonce : in  Interfaces.Unsigned_16) is
      C      : SHA3.Context (SHA3.SHAKE_128);
      Buf    : Stream_Element_Array (0 .. 5 * 168 + 2);
      Buflen : Natural;
      Ctr    : Natural := 0;

      --  Rejection sampling of coefficients from Buf (3 bytes per candidate).
      procedure Rej (Len : in Natural);

      procedure Rej (Len : in Natural) is
         Pos : Natural := 0;
      begin
         while Ctr < Ring.N and then Pos + 3 <= Len loop
            declare
               T : constant Interfaces.Unsigned_32
                 := Interfaces.Unsigned_32 (Buf (Stream_Element_Offset (Pos)))
                 or Interfaces.Shift_Left
                      (Interfaces.Unsigned_32 (Buf (Stream_Element_Offset (Pos + 1))), 8)
                 or Interfaces.Shift_Left
                      (Interfaces.Unsigned_32 (Buf (Stream_Element_Offset (Pos + 2))), 16);
            begin
               Pos := Pos + 3;
               if (T and 16#7F_FFFF#) < Ring.Q then
                  P (Ctr) := T and 16#7F_FFFF#;
                  Ctr := Ctr + 1;
               end if;
            end;
         end loop;
      end Rej;
   begin
      Stream128_Init (C, Seed, Nonce);
      Buflen := 5 * 168;
      C.Squeeze (Buf (0 .. Stream_Element_Offset (Buflen - 1)));
      Rej (Buflen);
      while Ctr < Ring.N loop
         declare
            Off : constant Natural := Buflen mod 3;
         begin
            Buf (0 .. Stream_Element_Offset (Off - 1))
              := Buf (Stream_Element_Offset (Buflen - Off) .. Stream_Element_Offset (Buflen - 1));
            C.Squeeze (Buf (Stream_Element_Offset (Off) .. Stream_Element_Offset (Off + 167)));
            Buflen := 168 + Off;
         end;
         Rej (Buflen);
      end loop;
   end Sample_Uniform;

   --  ------------------------------
   --  RejEtaPoly (FIPS 204, Algorithm 16) for eta = 2: sample a polynomial with
   --  coefficients in [-2, 2] from the SHAKE-256 stream seed || nonce.
   --  Coefficients are stored modulo q.
   --  ------------------------------
   procedure Sample_Eta (P     : out Poly;
                         Seed  : in  Stream_Element_Array;
                         Nonce : in  Interfaces.Unsigned_16) is
      C   : SHA3.Context (SHA3.SHAKE_256);
      Buf : Stream_Element_Array (0 .. 135);
      Ctr : Natural := 0;

      procedure Rej;

      procedure Rej is
         Pos : Natural := 0;
      begin
         while Ctr < Ring.N and then Pos < Buf'Length loop
            declare
               B  : constant Stream_Element := Buf (Stream_Element_Offset (Pos));
               T0 : constant Natural := Natural (B and 16#0F#);
               T1 : constant Natural
                 := Natural (Interfaces.Shift_Right (Interfaces.Unsigned_8 (B), 4));
            begin
               Pos := Pos + 1;
               if T0 < 15 then
                  P (Ctr) := To_Mod (ETA - Integer (T0 mod 5));
                  Ctr := Ctr + 1;
               end if;
               if T1 < 15 and then Ctr < Ring.N then
                  P (Ctr) := To_Mod (ETA - Integer (T1 mod 5));
                  Ctr := Ctr + 1;
               end if;
            end;
         end loop;
      end Rej;
   begin
      Stream256_Init (C, Seed, Nonce);
      C.Squeeze (Buf);
      Rej;
      while Ctr < Ring.N loop
         C.Squeeze (Buf);
         Rej;
      end loop;
   end Sample_Eta;

   --  ------------------------------
   --  ExpandMask / uniform_gamma1 (FIPS 204, Algorithm 17 with gamma1 = 2^17):
   --  sample a polynomial with coefficients in [-(gamma1-1), gamma1] by
   --  unpacking the SHAKE-256 stream seed || nonce (576 bytes).
   --  ------------------------------
   procedure Sample_Gamma1 (P     : out Poly;
                            Seed  : in  Stream_Element_Array;
                            Nonce : in  Interfaces.Unsigned_16) is
      C   : SHA3.Context (SHA3.SHAKE_256);
      Buf : Stream_Element_Array (1 .. POLYZ_PACKEDBYTES);
   begin
      Stream256_Init (C, Seed, Nonce);
      C.Squeeze (Buf);
      Polyz_Unpack (P, Buf);
   end Sample_Gamma1;

   --  ------------------------------
   --  SampleInBall (FIPS 204, Algorithm 20): sample the challenge polynomial c
   --  with TAU nonzero coefficients in {-1, 1} from SHAKE-256(ctilde).
   --  ------------------------------
   procedure Sample_In_Ball (C     : out Poly;
                             Ctil : in  Stream_Element_Array) is
      use Interfaces;
      Ctx   : SHA3.Context (SHA3.SHAKE_256);
      Buf   : Stream_Element_Array (0 .. 135);
      Signs : Unsigned_64 := 0;
      Pos   : Natural := 8;
   begin
      Ctx.Update (Ctil);
      Ctx.Finish;
      Ctx.Squeeze (Buf);
      for I in 0 .. 7 loop
         Signs := Signs or Shift_Left (Unsigned_64 (Buf (Stream_Element_Offset (I))), 8 * I);
      end loop;

      C := [others => 0];
      for I in Ring.N - TAU .. Ring.N - 1 loop
         declare
            B : Stream_Element;
         begin
            loop
               if Pos >= Buf'Length then
                  Ctx.Squeeze (Buf);
                  Pos := 0;
               end if;
               B := Buf (Stream_Element_Offset (Pos));
               Pos := Pos + 1;
               exit when Natural (B) <= I;
            end loop;
            C (I) := C (Natural (B));
            C (Natural (B)) := To_Mod (if (Signs and 1) = 0 then 1 else -1);
            Signs := Shift_Right (Signs, 1);
         end;
      end loop;
   end Sample_In_Ball;

   --  ==================== Bit packing (FIPS 204, Section 6) ====================
   --  Polynomial coefficients are stored modulo q in [0, q); the packing
   --  routines convert them back to their signed representative with Centered.

   --  ------------------------------
   --  Pack a polynomial with coefficients in [-eta, eta] (3 bits per coefficient).
   --  ------------------------------
   procedure Polyeta_Pack (R : out Stream_Element_Array; A : in Poly) is
   begin
      for I in 0 .. Ring.N / 8 - 1 loop
         declare
            T : array (0 .. 7) of Natural;
         begin
            for J in 0 .. 7 loop
               T (J) := ETA - Centered (A (8 * I + J));
            end loop;
            R (R'First + Stream_Element_Offset (3 * I)) := To_Byte
              (T (0) + (T (1) * 8) + (T (2) * 64));
            R (R'First + Stream_Element_Offset (3 * I + 1)) := To_Byte
              ((T (2) / 4) + (T (3) * 2) + (T (4) * 16) + (T (5) * 128));
            R (R'First + Stream_Element_Offset (3 * I + 2)) := To_Byte
              ((T (5) / 2) + (T (6) * 4) + (T (7) * 32));
         end;
      end loop;
   end Polyeta_Pack;

   --  ------------------------------
   --  Unpack a polynomial with coefficients in [-eta, eta].
   --  ------------------------------
   procedure Polyeta_Unpack (R : out Poly; A : in Stream_Element_Array) is
   begin
      for I in 0 .. Ring.N / 8 - 1 loop
         declare
            B0 : constant Natural := Natural (A (A'First + Stream_Element_Offset (3 * I)));
            B1 : constant Natural := Natural (A (A'First + Stream_Element_Offset (3 * I + 1)));
            B2 : constant Natural := Natural (A (A'First + Stream_Element_Offset (3 * I + 2)));
         begin
            R (8 * I + 0) := To_Mod (ETA - ((B0) mod 8));
            R (8 * I + 1) := To_Mod (ETA - ((B0 / 8) mod 8));
            R (8 * I + 2) := To_Mod (ETA - (((B0 / 64) + (B1 * 4)) mod 8));
            R (8 * I + 3) := To_Mod (ETA - ((B1 / 2) mod 8));
            R (8 * I + 4) := To_Mod (ETA - ((B1 / 16) mod 8));
            R (8 * I + 5) := To_Mod (ETA - (((B1 / 128) + (B2 * 2)) mod 8));
            R (8 * I + 6) := To_Mod (ETA - ((B2 / 4) mod 8));
            R (8 * I + 7) := To_Mod (ETA - ((B2 / 32) mod 8));
         end;
      end loop;
   end Polyeta_Unpack;

   --  ------------------------------
   --  Pack a polynomial t1 with 10-bit coefficients (4 coefficients per 5 bytes).
   --  ------------------------------
   procedure Polyt1_Pack (R : out Stream_Element_Array; A : in Poly) is
   begin
      for I in 0 .. Ring.N / 4 - 1 loop
         declare
            A0 : constant Natural := Natural (A (4 * I + 0));
            A1 : constant Natural := Natural (A (4 * I + 1));
            A2 : constant Natural := Natural (A (4 * I + 2));
            A3 : constant Natural := Natural (A (4 * I + 3));
         begin
            R (R'First + Stream_Element_Offset (5 * I)) := To_Byte (A0 mod 256);
            R (R'First + Stream_Element_Offset (5 * I + 1)) := To_Byte
  ((A0 / 256) + (A1 * 4));
            R (R'First + Stream_Element_Offset (5 * I + 2)) := To_Byte
  ((A1 / 64) + (A2 * 16));
            R (R'First + Stream_Element_Offset (5 * I + 3)) := To_Byte
  ((A2 / 16) + (A3 * 64));
            R (R'First + Stream_Element_Offset (5 * I + 4)) := To_Byte (A3 / 4);
         end;
      end loop;
   end Polyt1_Pack;

   --  ------------------------------
   --  Unpack a polynomial t1 with 10-bit coefficients.
   --  ------------------------------
   procedure Polyt1_Unpack (R : out Poly; A : in Stream_Element_Array) is
   begin
      for I in 0 .. Ring.N / 4 - 1 loop
         declare
            B0 : constant Natural := Natural (A (A'First + Stream_Element_Offset (5 * I)));
            B1 : constant Natural := Natural (A (A'First + Stream_Element_Offset (5 * I + 1)));
            B2 : constant Natural := Natural (A (A'First + Stream_Element_Offset (5 * I + 2)));
            B3 : constant Natural := Natural (A (A'First + Stream_Element_Offset (5 * I + 3)));
            B4 : constant Natural := Natural (A (A'First + Stream_Element_Offset (5 * I + 4)));
         begin
            R (4 * I + 0) := Interfaces.Unsigned_32 ((B0 + (B1 * 256)) mod 1024);
            R (4 * I + 1) := Interfaces.Unsigned_32 (((B1 / 4) + (B2 * 64)) mod 1024);
            R (4 * I + 2) := Interfaces.Unsigned_32 (((B2 / 16) + (B3 * 16)) mod 1024);
            R (4 * I + 3) := Interfaces.Unsigned_32 (((B3 / 64) + (B4 * 4)) mod 1024);
         end;
      end loop;
   end Polyt1_Unpack;

   --  ------------------------------
   --  Pack a polynomial t0 with coefficients in ]-2^12, 2^12] (13 bits per
   --  coefficient, 8 coefficients per 13 bytes).
   --  ------------------------------
   procedure Polyt0_Pack (R : out Stream_Element_Array; A : in Poly) is
   begin
      for I in 0 .. Ring.N / 8 - 1 loop
         declare
            T   : array (0 .. 7) of Natural;
            B   : constant Stream_Element_Offset := R'First + Stream_Element_Offset (13 * I);
         begin
            for J in 0 .. 7 loop
               T (J) := 2 ** (D - 1) - Centered (A (8 * I + J));
            end loop;
            R (B + 0)  := To_Byte (T (0) mod 256);
            R (B + 1)  := To_Byte (((T (0) / 256) + T (1) * 32) mod 256);
            R (B + 2)  := To_Byte ((T (1) / 8) mod 256);
            R (B + 3)  := To_Byte (((T (1) / 2048) + T (2) * 4) mod 256);
            R (B + 4)  := To_Byte (((T (2) / 64) + T (3) * 128) mod 256);
            R (B + 5)  := To_Byte ((T (3) / 2) mod 256);
            R (B + 6)  := To_Byte (((T (3) / 512) + T (4) * 16) mod 256);
            R (B + 7)  := To_Byte ((T (4) / 16) mod 256);
            R (B + 8)  := To_Byte (((T (4) / 4096) + T (5) * 2) mod 256);
            R (B + 9)  := To_Byte (((T (5) / 128) + T (6) * 64) mod 256);
            R (B + 10) := To_Byte ((T (6) / 4) mod 256);
            R (B + 11) := To_Byte (((T (6) / 1024) + T (7) * 8) mod 256);
            R (B + 12) := To_Byte ((T (7) / 32) mod 256);
         end;
      end loop;
   end Polyt0_Pack;

   --  ------------------------------
   --  Unpack a polynomial t0 (13 bits per coefficient).
   --  ------------------------------
   procedure Polyt0_Unpack (R : out Poly; A : in Stream_Element_Array) is
   begin
      for I in 0 .. Ring.N / 8 - 1 loop
         declare
            B : array (0 .. 12) of Natural;
            H : constant Integer := 2 ** (D - 1);
         begin
            for J in 0 .. 12 loop
               B (J) := Natural (A (A'First + Stream_Element_Offset (13 * I + J)));
            end loop;
            R (8 * I + 0) := To_Mod (H - ((B (0) + B (1) * 256) mod 8192));
            R (8 * I + 1) := To_Mod (H - (((B (1) / 32) + B (2) * 8 + B (3) * 2048) mod 8192));
            R (8 * I + 2) := To_Mod (H - (((B (3) / 4) + B (4) * 64) mod 8192));
            R (8 * I + 3) := To_Mod (H - (((B (4) / 128) + B (5) * 2 + B (6) * 512) mod 8192));
            R (8 * I + 4) := To_Mod (H - (((B (6) / 16) + B (7) * 16 + B (8) * 4096) mod 8192));
            R (8 * I + 5) := To_Mod (H - (((B (8) / 2) + B (9) * 128) mod 8192));
            R (8 * I + 6) := To_Mod (H - (((B (9) / 64) + B (10) * 4 + B (11) * 1024) mod 8192));
            R (8 * I + 7) := To_Mod (H - (((B (11) / 8) + B (12) * 32) mod 8192));
         end;
      end loop;
   end Polyt0_Unpack;

   --  ------------------------------
   --  Pack a polynomial z with coefficients in [-(gamma1-1), gamma1]
   --  (18 bits per coefficient, 4 coefficients per 9 bytes).
   --  ------------------------------
   procedure Polyz_Pack (R : out Stream_Element_Array; A : in Poly) is
   begin
      for I in 0 .. Ring.N / 4 - 1 loop
         declare
            T : array (0 .. 3) of Natural;
            B : constant Stream_Element_Offset := R'First + Stream_Element_Offset (9 * I);
         begin
            for J in 0 .. 3 loop
               T (J) := GAMMA1 - Centered (A (4 * I + J));
            end loop;
            R (B + 0) := To_Byte (T (0) mod 256);
            R (B + 1) := To_Byte ((T (0) / 256) mod 256);
            R (B + 2) := To_Byte (((T (0) / 65536) + T (1) * 4) mod 256);
            R (B + 3) := To_Byte ((T (1) / 64) mod 256);
            R (B + 4) := To_Byte (((T (1) / 16384) + T (2) * 16) mod 256);
            R (B + 5) := To_Byte ((T (2) / 16) mod 256);
            R (B + 6) := To_Byte (((T (2) / 4096) + T (3) * 64) mod 256);
            R (B + 7) := To_Byte ((T (3) / 4) mod 256);
            R (B + 8) := To_Byte ((T (3) / 1024) mod 256);
         end;
      end loop;
   end Polyz_Pack;

   --  ------------------------------
   --  Unpack a polynomial z (18 bits per coefficient).
   --  ------------------------------
   procedure Polyz_Unpack (R : out Poly; A : in Stream_Element_Array) is
   begin
      for I in 0 .. Ring.N / 4 - 1 loop
         declare
            B : array (0 .. 8) of Natural;
         begin
            for J in 0 .. 8 loop
               B (J) := Natural (A (A'First + Stream_Element_Offset (9 * I + J)));
            end loop;
            R (4 * I + 0) := To_Mod
              (GAMMA1 - ((B (0) + B (1) * 256 + B (2) * 65536) mod 262144));
            R (4 * I + 1) := To_Mod
              (GAMMA1 - (((B (2) / 4) + B (3) * 64 + B (4) * 16384) mod 262144));
            R (4 * I + 2) := To_Mod
              (GAMMA1 - (((B (4) / 16) + B (5) * 16 + B (6) * 4096) mod 262144));
            R (4 * I + 3) := To_Mod
              (GAMMA1 - (((B (6) / 64) + B (7) * 4 + B (8) * 1024) mod 262144));
         end;
      end loop;
   end Polyz_Unpack;

   --  ------------------------------
   --  Pack a polynomial w1 with 6-bit coefficients (gamma2 = (q-1)/88),
   --  4 coefficients per 3 bytes.
   --  ------------------------------
   procedure Polyw1_Pack (R : out Stream_Element_Array; A : in Poly) is
   begin
      for I in 0 .. Ring.N / 4 - 1 loop
         declare
            A0 : constant Natural := Centered (A (4 * I + 0));
            A1 : constant Natural := Centered (A (4 * I + 1));
            A2 : constant Natural := Centered (A (4 * I + 2));
            A3 : constant Natural := Centered (A (4 * I + 3));
         begin
            R (R'First + Stream_Element_Offset (3 * I)) := To_Byte (A0 + (A1 * 64));
            R (R'First + Stream_Element_Offset (3 * I + 1)) := To_Byte
  ((A1 / 4) + (A2 * 16));
            R (R'First + Stream_Element_Offset (3 * I + 2)) := To_Byte
  ((A2 / 16) + (A3 * 4));
         end;
      end loop;
   end Polyw1_Pack;

   --  ==================== Rounding (FIPS 204, Section 5.4?) ====================

   --  ------------------------------
   --  Power2Round (FIPS 204, Algorithm 11): for a in [0, q), compute a1, a0
   --  with a = a1 * 2^D + a0 and -2^(D-1) < a0 <= 2^(D-1).
   --  ------------------------------
   procedure Power2Round (A  : in  Interfaces.Unsigned_32;
                          A1 : out Interfaces.Unsigned_32;
                          A0 : out Integer) is
   begin
      A1 := Interfaces.Shift_Right (A + 2 ** (D - 1) - 1, D);
      A0 := Integer (A) - Integer (A1) * 2 ** D;
   end Power2Round;

   --  ------------------------------
   --  Decompose (FIPS 204, Algorithm 12) for gamma2 = (q-1)/88: for a in [0, q),
   --  compute a1 in [0, 43] and a0 with a = a1 * 2 * gamma2 + a0 and
   --  -gamma2 < a0 <= gamma2 (except when a1 = (q-1)/(2*gamma2), a1 is set to 0
   --  and a0 is negative).
   --  ------------------------------
   procedure Decompose (A  : in  Interfaces.Unsigned_32;
                        A1 : out Interfaces.Unsigned_32;
                        A0 : out Integer) is
      T : Interfaces.Unsigned_32;
   begin
      T  := Interfaces.Shift_Right (A + 127, 7);
      T  := Interfaces.Shift_Right (T * 11275 + 2 ** 23, 24);
      if T > 43 then
         T := 0;
      end if;
      A1 := T;
      A0 := Integer (A) - Integer (T) * 2 * GAMMA2;
      if A0 > (Integer (Ring.Q) - 1) / 2 then
         A0 := A0 - Integer (Ring.Q);
      end if;
   end Decompose;

   --  ------------------------------
   --  MakeHint (FIPS 204, Algorithm 13): returns 1 if the low bits a0 overflow
   --  into the high bits a1.
   --  ------------------------------
   function Make_Hint (A0, A1 : in Integer) return Natural is
   begin
      if A0 > GAMMA2 or else A0 < -GAMMA2 or else (A0 = -GAMMA2 and then A1 /= 0) then
         return 1;
      end if;
      return 0;
   end Make_Hint;

   --  ------------------------------
   --  UseHint (FIPS 204, Algorithm 14): correct the high bits of A according
   --  to the hint.
   --  ------------------------------
   function Use_Hint (A    : in  Interfaces.Unsigned_32;
                      Hint : in  Natural) return Interfaces.Unsigned_32 is
      A1 : Interfaces.Unsigned_32;
      A0 : Integer;
   begin
      Decompose (A, A1, A0);
      if Hint = 0 then
         return A1;
      elsif A0 > 0 then
         if A1 = 43 then
            return 0;
         end if;
         return A1 + 1;
      else
         if A1 = 0 then
            return 43;
         end if;
         return A1 - 1;
      end if;
   end Use_Hint;

   --  ------------------------------
   --  Check the infinity norm of a polynomial against the bound B.
   --  Returns True if some coefficient has absolute value >= B.
   --  ------------------------------
   function ChkNorm (A : in Poly; B : in Natural) return Boolean is
   begin
      for J in 0 .. Ring.N - 1 loop
         declare
            T : constant Integer := Centered (A (J));
         begin
            if (if T < 0 then -T else T) >= B then
               return True;
            end if;
         end;
      end loop;
      return False;
   end ChkNorm;

   function ChkNorm (V : in PolyVec_L; B : in Natural) return Boolean is
   begin
      for I in 0 .. L - 1 loop
         if ChkNorm (V (I), B) then
            return True;
         end if;
      end loop;
      return False;
   end ChkNorm;

   function ChkNorm (V : in PolyVec_K; B : in Natural) return Boolean is
   begin
      for I in 0 .. K - 1 loop
         if ChkNorm (V (I), B) then
            return True;
         end if;
      end loop;
      return False;
   end ChkNorm;

   --  ==================== Vector operations ====================

   --  ------------------------------
   --  Return A + B (mod q).
   --  ------------------------------
   function Poly_Add (A, B : in Poly) return Poly is
      R : Poly;
   begin
      Ring.Add (A, B, R);
      return R;
   end Poly_Add;

   --  ------------------------------
   --  Return A - B (mod q).
   --  ------------------------------
   function Poly_Sub (A, B : in Poly) return Poly is
      R : Poly;
   begin
      Ring.Sub (A, B, R);
      return R;
   end Poly_Sub;

   --  V := V + U.
   procedure VecL_Add (V : in out PolyVec_L; U : in PolyVec_L) is
   begin
      for I in 0 .. L - 1 loop
         V (I) := Poly_Add (V (I), U (I));
      end loop;
   end VecL_Add;

   --  V := V + U.
   procedure VecK_Add (V : in out PolyVec_K; U : in PolyVec_K) is
   begin
      for I in 0 .. K - 1 loop
         V (I) := Poly_Add (V (I), U (I));
      end loop;
   end VecK_Add;

   --  V := V - U.
   procedure VecK_Sub (V : in out PolyVec_K; U : in PolyVec_K) is
   begin
      for I in 0 .. K - 1 loop
         V (I) := Poly_Sub (V (I), U (I));
      end loop;
   end VecK_Sub;

   procedure VecL_NTT (V : in out PolyVec_L) is
   begin
      for I in 0 .. L - 1 loop
         Ring.NTT (V (I));
      end loop;
   end VecL_NTT;

   procedure VecK_NTT (V : in out PolyVec_K) is
   begin
      for I in 0 .. K - 1 loop
         Ring.NTT (V (I));
      end loop;
   end VecK_NTT;

   procedure VecL_Inv_NTT (V : in out PolyVec_L) is
   begin
      for I in 0 .. L - 1 loop
         Ring.Inv_NTT (V (I));
      end loop;
   end VecL_Inv_NTT;

   procedure VecK_Inv_NTT (V : in out PolyVec_K) is
   begin
      for I in 0 .. K - 1 loop
         Ring.Inv_NTT (V (I));
      end loop;
   end VecK_Inv_NTT;

   --  r[i] = a (*) v[i] (pointwise in NTT domain).
   procedure VecL_Pointwise (R : out PolyVec_L; A : in Poly; V : in PolyVec_L) is
   begin
      for I in 0 .. L - 1 loop
         Ring.Pointwise_Mul (A, V (I), R (I));
      end loop;
   end VecL_Pointwise;

   procedure VecK_Pointwise (R : out PolyVec_K; A : in Poly; V : in PolyVec_K) is
   begin
      for I in 0 .. K - 1 loop
         Ring.Pointwise_Mul (A, V (I), R (I));
      end loop;
   end VecK_Pointwise;

   --  w = sum_j mat[i][j] (*) v[j] (matrix-vector product in NTT domain).
   procedure Matrix_Pointwise (T   : out PolyVec_K;
                               Mat : in  Matrix;
                               V   : in  PolyVec_L) is
      Acc : Poly;
   begin
      for I in 0 .. K - 1 loop
         Ring.Pointwise_Mul (Mat (I, 0), V (0), T (I));
         for J in 1 .. L - 1 loop
            Ring.Pointwise_Mul (Mat (I, J), V (J), Acc);
            T (I) := Poly_Add (T (I), Acc);
         end loop;
      end loop;
   end Matrix_Pointwise;

   --  ExpandA (FIPS 204, Algorithm 21?): mat[i][j] = RejNTTPoly(rho || j || i).
   procedure Matrix_Expand (Mat : out Matrix; Rho : in Stream_Element_Array) is
   begin
      for I in 0 .. K - 1 loop
         for J in 0 .. L - 1 loop
            Sample_Uniform (Mat (I, J), Rho, Interfaces.Unsigned_16 (I * 256 + J));
         end loop;
      end loop;
   end Matrix_Expand;

   --  ------------------------------
   --  ExpandS: s1[i] = RejEtaPoly(rhoprime || i), s2[i] = RejEtaPoly(rhoprime || L + i).
   --  ------------------------------
   procedure Sample_S1_S2 (S1       : out PolyVec_L;
                           S2       : out PolyVec_K;
                           RhoPrime : in  Stream_Element_Array) is
   begin
      for I in 0 .. L - 1 loop
         Sample_Eta (S1 (I), RhoPrime, Interfaces.Unsigned_16 (I));
      end loop;
      for I in 0 .. K - 1 loop
         Sample_Eta (S2 (I), RhoPrime, Interfaces.Unsigned_16 (L + I));
      end loop;
   end Sample_S1_S2;

   --  y[i] = uniform_gamma1(rhoprime || L*nonce + i).
   procedure Sample_Y (Y     : out PolyVec_L;
                       RhoPrime : in  Stream_Element_Array;
                       Nonce : in  Interfaces.Unsigned_16) is
   begin
      for I in 0 .. L - 1 loop
         Sample_Gamma1 (Y (I), RhoPrime, Interfaces.Unsigned_16 (L * Natural (Nonce) + I));
      end loop;
   end Sample_Y;

   --  w[i] <<= D (mod q).
   procedure VecK_ShiftL (V : in out PolyVec_K) is
   begin
      for I in 0 .. K - 1 loop
         for J in 0 .. Ring.N - 1 loop
            V (I) (J) := Ring.Mul_Mod (V (I) (J), Interfaces.Unsigned_32 (2 ** D));
         end loop;
      end loop;
   end VecK_ShiftL;

   --  power2round on a whole K-vector: V := high bits, V0 := low bits (mod q).
   procedure VecK_Power2Round (V : in out PolyVec_K; V0 : out PolyVec_K) is
   begin
      for I in 0 .. K - 1 loop
         for J in 0 .. Ring.N - 1 loop
            declare
               A1 : Interfaces.Unsigned_32;
               A0 : Integer;
            begin
               Power2Round (V (I) (J), A1, A0);
               V (I) (J) := A1;
               V0 (I) (J) := To_Mod (A0);
            end;
         end loop;
      end loop;
   end VecK_Power2Round;

   --  decompose on a whole K-vector: V1 := high bits (in [0, 43]), V0 := low bits (mod q).
   procedure VecK_Decompose (V1, V0 : out PolyVec_K; V : in PolyVec_K) is
   begin
      for I in 0 .. K - 1 loop
         for J in 0 .. Ring.N - 1 loop
            declare
               A1 : Interfaces.Unsigned_32;
               A0 : Integer;
            begin
               Decompose (V (I) (J), A1, A0);
               V1 (I) (J) := A1;
               V0 (I) (J) := To_Mod (A0);
            end;
         end loop;
      end loop;
   end VecK_Decompose;

   --  Compute the hint vector: H[i][j] = MakeHint(V0[i][j], V1[i][j]);
   --  Returns the number of hints.
   function VecK_Make_Hint (H : out PolyVec_K; V0, V1 : in PolyVec_K) return Natural is
      S : Natural := 0;
   begin
      for I in 0 .. K - 1 loop
         for J in 0 .. Ring.N - 1 loop
            H (I) (J) := Interfaces.Unsigned_32
              (Make_Hint (Centered (V0 (I) (J)), Centered (V1 (I) (J))));
            S := S + Natural (H (I) (J));
         end loop;
      end loop;
      return S;
   end VecK_Make_Hint;

   --  w[i][j] = UseHint(w[i][j], H[i][j]).
   procedure VecK_Use_Hint (W : in out PolyVec_K; H : in PolyVec_K) is
   begin
      for I in 0 .. K - 1 loop
         for J in 0 .. Ring.N - 1 loop
            W (I) (J) := Use_Hint (W (I) (J), Natural (H (I) (J)));
         end loop;
      end loop;
   end VecK_Use_Hint;

   --  ==================== Key packing ====================

   --  pk = rho || t1 (packed).
   procedure Pack_Pk (Pk : out Public_Key; Rho : in Stream_Element_Array; T1 : in PolyVec_K) is
   begin
      Pk (1 .. SEEDBYTES) := Rho;
      for I in 0 .. K - 1 loop
         Polyt1_Pack (Pk (Stream_Element_Offset (SEEDBYTES + 1 + I * POLYT1_PACKEDBYTES)
                          .. Stream_Element_Offset (SEEDBYTES + (I + 1) * POLYT1_PACKEDBYTES)),
                      T1 (I));
      end loop;
   end Pack_Pk;

   procedure Unpack_Pk (Pk : in Public_Key; Rho : out Seed_Array; T1 : out PolyVec_K) is
   begin
      Rho := Pk (1 .. SEEDBYTES);
      for I in 0 .. K - 1 loop
         Polyt1_Unpack (T1 (I),
                        Pk (Stream_Element_Offset (SEEDBYTES + 1 + I * POLYT1_PACKEDBYTES)
                            .. Stream_Element_Offset (SEEDBYTES + (I + 1) * POLYT1_PACKEDBYTES)));
      end loop;
   end Unpack_Pk;

   --  sk = rho || key || tr || s1 || s2 || t0 (packed).
   procedure Pack_Sk (Sk  : out Private_Key;
                      Rho : in  Stream_Element_Array;
                      Key : in  Stream_Element_Array;
                      Tr  : in  Stream_Element_Array;
                      T0  : in  PolyVec_K;
                      S1  : in  PolyVec_L;
                      S2  : in  PolyVec_K) is
      Pos : Stream_Element_Offset := 1;
   begin
      Sk.Secret (1 .. SEEDBYTES) := Rho;
      Pos := Pos + SEEDBYTES;
      Sk.Secret (Pos .. Pos + SEEDBYTES - 1) := Key;
      Pos := Pos + SEEDBYTES;
      Sk.Secret (Pos .. Pos + TRBYTES - 1) := Tr;
      Pos := Pos + TRBYTES;
      for I in 0 .. L - 1 loop
         Polyeta_Pack (Sk.Secret (Pos .. Pos + POLYETA_PACKEDBYTES - 1), S1 (I));
         Pos := Pos + POLYETA_PACKEDBYTES;
      end loop;
      for I in 0 .. K - 1 loop
         Polyeta_Pack (Sk.Secret (Pos .. Pos + POLYETA_PACKEDBYTES - 1), S2 (I));
         Pos := Pos + POLYETA_PACKEDBYTES;
      end loop;
      for I in 0 .. K - 1 loop
         Polyt0_Pack (Sk.Secret (Pos .. Pos + POLYT0_PACKEDBYTES - 1), T0 (I));
         Pos := Pos + POLYT0_PACKEDBYTES;
      end loop;
   end Pack_Sk;

   procedure Unpack_Sk (Sk  : in  Private_Key;
                        Rho : out Seed_Array;
                        Key : out Seed_Array;
                        Tr  : out Tr_Array;
                        T0  : out PolyVec_K;
                        S1  : out PolyVec_L;
                        S2  : out PolyVec_K) is
      Pos : Stream_Element_Offset := 1;
   begin
      Rho := Sk.Secret (1 .. SEEDBYTES);
      Pos := Pos + SEEDBYTES;
      Key := Sk.Secret (Pos .. Pos + SEEDBYTES - 1);
      Pos := Pos + SEEDBYTES;
      Tr := Sk.Secret (Pos .. Pos + TRBYTES - 1);
      Pos := Pos + TRBYTES;
      for I in 0 .. L - 1 loop
         Polyeta_Unpack (S1 (I), Sk.Secret (Pos .. Pos + POLYETA_PACKEDBYTES - 1));
         Pos := Pos + POLYETA_PACKEDBYTES;
      end loop;
      for I in 0 .. K - 1 loop
         Polyeta_Unpack (S2 (I), Sk.Secret (Pos .. Pos + POLYETA_PACKEDBYTES - 1));
         Pos := Pos + POLYETA_PACKEDBYTES;
      end loop;
      for I in 0 .. K - 1 loop
         Polyt0_Unpack (T0 (I), Sk.Secret (Pos .. Pos + POLYT0_PACKEDBYTES - 1));
         Pos := Pos + POLYT0_PACKEDBYTES;
      end loop;
   end Unpack_Sk;

   --  sig = ctilde || z (packed) || h (encoded).
   procedure Pack_Sig (Sig  : out Signature;
                       Ctil : in  Stream_Element_Array;
                       Z    : in  PolyVec_L;
                       H    : in  PolyVec_K) is
      K2 : Natural := 0;
   begin
      Sig (1 .. CTILDEBYTES) := Ctil;
      for I in 0 .. L - 1 loop
         Polyz_Pack (Sig (Stream_Element_Offset (CTILDEBYTES + 1 + I * POLYZ_PACKEDBYTES)
                          .. Stream_Element_Offset (CTILDEBYTES + (I + 1) * POLYZ_PACKEDBYTES)),
                      Z (I));
      end loop;
      declare
         Base : constant Stream_Element_Offset
           := Stream_Element_Offset (CTILDEBYTES + L * POLYZ_PACKEDBYTES + 1);
      begin
         Sig (Base .. Base + OMEGA + K - 1) := [others => 0];
         for I in 0 .. K - 1 loop
            for J in 0 .. Ring.N - 1 loop
               if H (I) (J) /= 0 then
                  Sig (Base + Stream_Element_Offset (K2)) := Stream_Element (J);
                  K2 := K2 + 1;
               end if;
            end loop;
            Sig (Base + Stream_Element_Offset (OMEGA + I)) := Stream_Element (K2);
         end loop;
      end;
   end Pack_Sig;

   --  Unpack sig; returns False if the hint encoding is malformed.
   function Unpack_Sig (Sig  : in  Stream_Element_Array;
                        Ctil : out Ctilde_Array;
                        Z    : out PolyVec_L;
                        H    : out PolyVec_K) return Boolean is
      K2 : Natural := 0;
   begin
      Ctil := Sig (1 .. CTILDEBYTES);
      for I in 0 .. L - 1 loop
         Polyz_Unpack (Z (I),
                       Sig (Stream_Element_Offset (CTILDEBYTES + 1 + I * POLYZ_PACKEDBYTES)
                           .. Stream_Element_Offset (CTILDEBYTES + (I + 1) * POLYZ_PACKEDBYTES)));
      end loop;
      declare
         Base : constant Stream_Element_Offset
           := Stream_Element_Offset (CTILDEBYTES + L * POLYZ_PACKEDBYTES + 1);
      begin
         for I in 0 .. K - 1 loop
            H (I) := [others => 0];
            declare
               Cnt : constant Natural := Natural (Sig (Base + Stream_Element_Offset (OMEGA + I)));
            begin
               if Cnt < K2 or else Cnt > OMEGA then
                  return False;
               end if;
               for J in K2 .. Cnt - 1 loop
                  declare
                     Idx : constant Natural := Natural (Sig (Base + Stream_Element_Offset (J)));
                  begin
                     if J > K2
                       and then Idx <= Natural (Sig (Base + Stream_Element_Offset (J - 1)))
                     then
                        return False;
                     end if;
                     H (I) (Idx) := 1;
                  end;
               end loop;
               K2 := Cnt;
            end;
         end loop;
         for J in K2 .. OMEGA - 1 loop
            if Sig (Base + Stream_Element_Offset (J)) /= 0 then
               return False;
            end if;
         end loop;
      end;
      return True;
   end Unpack_Sig;

   --  ==================== KeyGen / Sign / Verify ====================

   --  ------------------------------
   --  ML-DSA-44 KeyGen (FIPS 204, Algorithm 1) from a 32-byte seed.
   --  ------------------------------
   procedure KeyGen (Seed : in  Stream_Element_Array;
                     Pk   : out Public_Key;
                     Sk   : out Private_Key) is
      Seedbuf : Stream_Element_Array (1 .. 2 * SEEDBYTES + CRHBYTES);
      Rho     : Seed_Array;
      RhoPrime : Crh_Array;
      Key     : Seed_Array;
      Tr      : Tr_Array;
      Mat     : Matrix;
      S1, S1Hat : PolyVec_L;
      S2, T1, T0 : PolyVec_K;
   begin
      Seedbuf (1 .. SEEDBYTES) := Seed;
      Seedbuf (SEEDBYTES + 1) := Stream_Element (K);
      Seedbuf (SEEDBYTES + 2) := Stream_Element (L);
      SHA3.Hash (SHA3.SHAKE_256, Seedbuf (1 .. SEEDBYTES + 2), Seedbuf);
      Rho      := Seedbuf (1 .. SEEDBYTES);
      RhoPrime := Seedbuf (SEEDBYTES + 1 .. SEEDBYTES + CRHBYTES);
      Key      := Seedbuf (SEEDBYTES + CRHBYTES + 1 .. 2 * SEEDBYTES + CRHBYTES);

      Matrix_Expand (Mat, Rho);
      Sample_S1_S2 (S1, S2, RhoPrime);

      S1Hat := S1;
      VecL_NTT (S1Hat);
      Matrix_Pointwise (T1, Mat, S1Hat);
      VecK_Inv_NTT (T1);
      VecK_Add (T1, S2);

      VecK_Power2Round (T1, T0);
      Pack_Pk (Pk, Rho, T1);

      Crh (Pk, Tr);
      Pack_Sk (Sk, Rho, Key, Tr, T0, S1, S2);
   end KeyGen;

   --  ------------------------------
   --  ML-DSA-44 Sign (FIPS 204, Algorithm 2) with rnd = 0 (deterministic).
   --  ------------------------------
   function Sign_Internal (Sk      : in  Private_Key;
                           Message : in  Stream_Element_Array;
                           Rnd     : in  Stream_Element_Array) return Signature is
      Rho      : Seed_Array;
      Tr       : Tr_Array;
      Key      : Seed_Array;
      Mu       : Crh_Array;
      RhoPrime : Crh_Array;
      Rndbuf   : Stream_Element_Array (1 .. RNDBYTES);
      Mat      : Matrix;
      S1, Y, Z  : PolyVec_L;
      S2, T0, W, W1, W0, H : PolyVec_K;
      Cp       : Poly;
      Ctil     : Ctilde_Array;
      W1buf    : Stream_Element_Array (1 .. K * POLYW1_PACKEDBYTES);
      Sig      : Signature;
      Nonce    : Interfaces.Unsigned_16 := 0;
      N        : Natural;
   begin
      Unpack_Sk (Sk, Rho, Key, Tr, T0, S1, S2);

      --  mu = CRH(tr || 0x00 || 0x00 || M) (FIPS 204, empty context string)
      Compute_Mu (Tr, Message, Mu);

      --  rhoprime = CRH(key || rnd || mu)
      Rndbuf := Rnd;
      declare
         Buf : Stream_Element_Array (1 .. SEEDBYTES + RNDBYTES + CRHBYTES);
      begin
         Buf (1 .. SEEDBYTES) := Key;
         Buf (SEEDBYTES + 1 .. SEEDBYTES + RNDBYTES) := Rndbuf;
         Buf (SEEDBYTES + RNDBYTES + 1 .. Buf'Last) := Mu;
         Crh (Buf, RhoPrime);
      end;

      Matrix_Expand (Mat, Rho);
      VecL_NTT (S1);
      VecK_NTT (S2);
      VecK_NTT (T0);

      <<Rej>>
      loop
         --  Sample y and compute w = A y
         Sample_Y (Y, RhoPrime, Nonce);
         Nonce := Nonce + 1;

         Z := Y;
         VecL_NTT (Z);
         Matrix_Pointwise (W, Mat, Z);
         VecK_Inv_NTT (W);

         --  Decompose w and compute the challenge
         VecK_Decompose (W1, W0, W);
         for I in 0 .. K - 1 loop
            Polyw1_Pack (W1buf (Stream_Element_Offset (1 + I * POLYW1_PACKEDBYTES)
                                .. Stream_Element_Offset ((I + 1) * POLYW1_PACKEDBYTES)),
                         W1 (I));
         end loop;
         declare
            Buf : Stream_Element_Array (1 .. CRHBYTES + W1buf'Length);
         begin
            Buf (1 .. CRHBYTES) := Mu;
            Buf (CRHBYTES + 1 .. Buf'Last) := W1buf;
            SHA3.Hash (SHA3.SHAKE_256, Buf, Ctil);
         end;
         Sample_In_Ball (Cp, Ctil);
         Ring.NTT (Cp);

         --  z = y + c s1; reject if ||z||_inf >= gamma1 - beta
         VecL_Pointwise (Z, Cp, S1);
         VecL_Inv_NTT (Z);
         VecL_Add (Z, Y);
         if ChkNorm (Z, GAMMA1 - BETA) then
            goto Rej;
         end if;

         --  w0 = w0 - c s2; reject if ||w0||_inf >= gamma2 - beta
         VecK_Pointwise (H, Cp, S2);
         VecK_Inv_NTT (H);
         VecK_Sub (W0, H);
         if ChkNorm (W0, GAMMA2 - BETA) then
            goto Rej;
         end if;

         --  h = c t0; reject if ||h||_inf >= gamma2
         VecK_Pointwise (H, Cp, T0);
         VecK_Inv_NTT (H);
         if ChkNorm (H, GAMMA2) then
            goto Rej;
         end if;

         --  w0 = w0 + h; compute the hints; reject if more than OMEGA hints
         VecK_Add (W0, H);
         N := VecK_Make_Hint (H, W0, W1);
         if N > OMEGA then
            goto Rej;
         end if;
         exit;
      end loop;

      Pack_Sig (Sig, Ctil, Z, H);
      return Sig;
   end Sign_Internal;

   --  ------------------------------
   --  ML-DSA-44 Verify (FIPS 204, Algorithm 3).
   --  ------------------------------
   function Verify_Internal (Pk      : in  Public_Key;
                             Message : in  Stream_Element_Array;
                             Sig     : in  Stream_Element_Array) return Boolean is
      Rho  : Seed_Array;
      Tr   : Tr_Array;
      Mu   : Crh_Array;
      T1, W1, H, Tc : PolyVec_K;
      Z    : PolyVec_L;
      Cp   : Poly;
      Ctil, C2 : Ctilde_Array;
      W1buf : Stream_Element_Array (1 .. K * POLYW1_PACKEDBYTES);
      Mat  : Matrix;
   begin
      if Sig'Length /= Signature_Size (ML_DSA_44) then
         return False;
      end if;
      Unpack_Pk (Pk, Rho, T1);
      if not Unpack_Sig (Sig, Ctil, Z, H) then
         return False;
      end if;
      if ChkNorm (Z, GAMMA1 - BETA) then
         return False;
      end if;

      --  mu = CRH(H(pk) || 0x00 || 0x00 || M) (FIPS 204, empty context string)
      Crh (Pk, Tr);
      Compute_Mu (Tr, Message, Mu);

      Sample_In_Ball (Cp, Ctil);
      Matrix_Expand (Mat, Rho);

      VecL_NTT (Z);
      Matrix_Pointwise (W1, Mat, Z);

      Ring.NTT (Cp);
      VecK_ShiftL (T1);
      VecK_NTT (T1);
      VecK_Pointwise (Tc, Cp, T1);

      VecK_Sub (W1, Tc);
      VecK_Inv_NTT (W1);

      VecK_Use_Hint (W1, H);
      for I in 0 .. K - 1 loop
         Polyw1_Pack (W1buf (Stream_Element_Offset (1 + I * POLYW1_PACKEDBYTES)
                             .. Stream_Element_Offset ((I + 1) * POLYW1_PACKEDBYTES)),
                      W1 (I));
      end loop;

      declare
         Buf : Stream_Element_Array (1 .. CRHBYTES + W1buf'Length);
      begin
         Buf (1 .. CRHBYTES) := Mu;
         Buf (CRHBYTES + 1 .. Buf'Last) := W1buf;
         SHA3.Hash (SHA3.SHAKE_256, Buf, C2);
      end;
      return Ctil = C2;
   end Verify_Internal;

   --  ==================== Public API ====================

   procedure Create_Private_Key (Gen : in out Util.Encoders.Random.Generator'Class;
                                 Key : out Private_Key) is
      Seed : Stream_Element_Array (1 .. SEEDBYTES);
      Pk   : Public_Key;
   begin
      Util.Encoders.Random.Generate (Gen, Seed);
      KeyGen (Seed, Pk, Key);
   end Create_Private_Key;

   procedure Create_Private_Key (Seed : in Stream_Element_Array;
                                 Key  : out Private_Key) is
      Pk : Public_Key;
   begin
      KeyGen (Seed, Pk, Key);
   end Create_Private_Key;

   function Get_Public_Key (Key : in Private_Key) return Public_Key is
      Rho  : Seed_Array;
      Key2 : Seed_Array;
      Tr   : Tr_Array;
      T0   : PolyVec_K;
      S1   : PolyVec_L;
      S2   : PolyVec_K;
      Mat  : Matrix;
      S1Hat : PolyVec_L;
      T1   : PolyVec_K;
      Pk   : Public_Key;
   begin
      Unpack_Sk (Key, Rho, Key2, Tr, T0, S1, S2);
      Matrix_Expand (Mat, Rho);
      S1Hat := S1;
      VecL_NTT (S1Hat);
      Matrix_Pointwise (T1, Mat, S1Hat);
      VecK_Inv_NTT (T1);
      VecK_Add (T1, S2);
      declare
         T0b : PolyVec_K;
      begin
         VecK_Power2Round (T1, T0b);
      end;
      Pack_Pk (Pk, Rho, T1);
      return Pk;
   end Get_Public_Key;

   function Sign (Key     : in Private_Key;
                  Message : in Stream_Element_Array) return Signature is
      Rnd : constant Stream_Element_Array (1 .. RNDBYTES) := [others => 0];
   begin
      return Sign_Internal (Key, Message, Rnd);
   end Sign;

   function Verify (Public    : in Public_Key;
                    Message   : in Stream_Element_Array;
                    Signature : in Stream_Element_Array) return Boolean is
   begin
      return Verify_Internal (Public, Message, Signature);
   end Verify;

end Util.Encoders.MLDSA;
