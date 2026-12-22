-----------------------------------------------------------------------
--  util-encoders-p256 -- NIST P-256 (secp256r1) field and curve arithmetic
--  Copyright (C) 2026 Stephane Carrez
--  Written by Stephane Carrez (Stephane.Carrez@gmail.com)
--  SPDX-License-Identifier: Apache-2.0
-----------------------------------------------------------------------

package body Util.Encoders.P256 is

   use type Interfaces.Unsigned_32;
   use type Interfaces.Unsigned_64;
   use type Limbs8;

   subtype Limb is Interfaces.Unsigned_32;
   P_Plus_1_Div_4 : constant Limbs8 := [16#00000000#, 16#00000000#, 16#40000000#, 16#00000000#,
                                        16#00000000#, 16#40000000#, 16#C0000000#, 16#3FFFFFFF#];

   --  ====================== Field elements (mod p) ======================

   B_Mont : constant Fe := Limbs.To_Mont (Curve_B, P_Ctx);

   function Fe_Is_Zero (A : in Fe) return Boolean is
   begin
      for I in 0 .. 7 loop
         if A (I) /= 0 then
            return False;
         end if;
      end loop;
      return True;
   end Fe_Is_Zero;

   function Fe_From_U64 (V : in Interfaces.Unsigned_64) return Fe is
      R : Limbs8 := [others => 0];
   begin
      R (0) := Limb (V and 16#FFFF_FFFF#);
      R (1) := Limb (Interfaces.Shift_Right (V, 32));
      return Limbs.To_Mont (R, P_Ctx);
   end Fe_From_U64;

   procedure Fe_To_Bytes (A : in Fe; Data : out Ada.Streams.Stream_Element_Array) is
   begin
      Limbs8_To_Bytes (Limbs.From_Mont (A, P_Ctx), Data);
   end Fe_To_Bytes;

   --  ====================== Scalars (mod n) ======================

   function Sc_Reduce (A : in Limbs8) return Limbs8 is
   begin
      if Limbs.Ge (A, N) then
         declare
            Ignore : Limb;
            T      : constant Limbs8 := Limbs.Sub (A, N, Ignore);
         begin
            return T;
         end;
      end if;
      return A;
   end Sc_Reduce;

   function Sc_Is_Zero (A : in Limbs8) return Boolean is
   begin
      for I in 0 .. 7 loop
         if A (I) /= 0 then
            return False;
         end if;
      end loop;
      return True;
   end Sc_Is_Zero;

   --  ====================== Curve points ======================

   function Point_Identity return Point is
     ((X => Fe_Zero, Y => Fe_Zero, Z => Fe_Zero));

   function Point_Is_Infinity (P : in Point) return Boolean is
   begin
      return Fe_Is_Zero (P.Z);
   end Point_Is_Infinity;

   --  Point doubling on y^2 = x^3 - 3x + b (Jacobian coordinates, EFD dbl-2001-b).
   function Point_Double (P : in Point) return Point is
   begin
      if Point_Is_Infinity (P) or else Fe_Is_Zero (P.Y) then
         return Point_Identity;
      end if;
      declare
         YY : constant Fe := Fe_Sqr (P.Y);
         S  : constant Fe
           := Fe_Mul (Fe_Add (Fe_Add (P.X, P.X), Fe_Add (P.X, P.X)), YY);  --  4*X*Y^2
         Z4 : constant Fe := Fe_Sqr (Fe_Sqr (P.Z));
         M  : constant Fe
           := Fe_Mul (Fe_From_U64 (3), Fe_Sub (Fe_Sqr (P.X), Z4));  --  3*(X^2 - Z^4)
         M2 : constant Fe := Fe_Sqr (M);
         X3 : constant Fe := Fe_Sub (M2, Fe_Add (S, S));
         Y3 : constant Fe
           := Fe_Sub (Fe_Mul (M, Fe_Sub (S, X3)), Fe_Mul (Fe_Sqr (YY), Fe_From_U64 (8)));
         Z3 : constant Fe := Fe_Mul (Fe_Add (P.Y, P.Y), P.Z);  --  2*Y*Z
      begin
         return (X => X3, Y => Y3, Z => Z3);
      end;
   end Point_Double;

   --  Point addition (Jacobian coordinates, EFD add-2007-bl).
   function Point_Add (P, Q : in Point) return Point is
   begin
      if Point_Is_Infinity (P) then
         return Q;
      end if;
      if Point_Is_Infinity (Q) then
         return P;
      end if;
      declare
         Z1Z1 : constant Fe := Fe_Sqr (P.Z);
         Z2Z2 : constant Fe := Fe_Sqr (Q.Z);
         U1   : constant Fe := Fe_Mul (P.X, Z2Z2);
         U2   : constant Fe := Fe_Mul (Q.X, Z1Z1);
         S1   : constant Fe := Fe_Mul (Fe_Mul (P.Y, Z2Z2), Q.Z);
         S2   : constant Fe := Fe_Mul (Fe_Mul (Q.Y, Z1Z1), P.Z);
      begin
         if U1 = U2 then
            if S1 = S2 then
               return Point_Double (P);
            else
               return Point_Identity;
            end if;
         end if;
         declare
            H  : constant Fe := Fe_Sub (U2, U1);
            I  : constant Fe := Fe_Sqr (Fe_Add (H, H));  --  (2H)^2
            J  : constant Fe := Fe_Mul (H, I);
            R  : constant Fe := Fe_Add (Fe_Sub (S2, S1), Fe_Sub (S2, S1));  --  2*(S2-S1)
            V  : constant Fe := Fe_Mul (U1, I);
            X3 : constant Fe := Fe_Sub (Fe_Sub (Fe_Sqr (R), J), Fe_Add (V, V));
            Y3 : constant Fe := Fe_Sub (Fe_Mul (R, Fe_Sub (V, X3)), Fe_Mul (Fe_Add (S1, S1), J));
            Z3 : constant Fe
              := Fe_Mul (Fe_Sub (Fe_Sub (Fe_Sqr (Fe_Add (P.Z, Q.Z)), Z1Z1), Z2Z2), H);
         begin
            return (X => X3, Y => Y3, Z => Z3);
         end;
      end;
   end Point_Add;

   function Scalar_Mult (K : in Limbs8; P : in Point) return Point is
      R : Point := Point_Identity;
   begin
      for I in reverse 0 .. 255 loop
         R := Point_Double (R);
         if Limbs.Get_Bit (K, I) then
            R := Point_Add (R, P);
         end if;
      end loop;
      return R;
   end Scalar_Mult;

   function Base_Point return Point is
     ((X => Limbs.To_Mont (Base_X, P_Ctx),
       Y => Limbs.To_Mont (Base_Y, P_Ctx),
       Z => Fe_One));

   function Point_On_Curve (P : in Point) return Boolean is
   begin
      if Point_Is_Infinity (P) then
         return False;
      end if;
      declare
         X2  : constant Fe := Fe_Sqr (P.X);
         Rhs : constant Fe := Fe_Add (Fe_Sub (Fe_Mul (X2, P.X),
                                              Fe_Add (P.X, Fe_Add (P.X, P.X))),
                                      B_Mont);
      begin
         return Fe_Sqr (P.Y) = Rhs;
      end;
   end Point_On_Curve;

   function Point_Encode (P : in Point) return Ada.Streams.Stream_Element_Array is
      R : Ada.Streams.Stream_Element_Array (1 .. 65);
   begin
      if Point_Is_Infinity (P) then
         raise Encoding_Error with "Cannot encode the point at infinity";
      end if;
      declare
         Zinv  : constant Fe := Fe_Inv (P.Z);
         Zinv2 : constant Fe := Fe_Sqr (Zinv);
         X     : constant Fe := Fe_Mul (P.X, Zinv2);
         Y     : constant Fe := Fe_Mul (P.Y, Fe_Mul (Zinv2, Zinv));
         Xb, Yb : Ada.Streams.Stream_Element_Array (1 .. 32);
      begin
         Fe_To_Bytes (X, Xb);
         Fe_To_Bytes (Y, Yb);
         R (1) := 16#04#;
         R (2 .. 33) := Xb;
         R (34 .. 65) := Yb;
         return R;
      end;
   end Point_Encode;

   function Point_Decode (Data : in Ada.Streams.Stream_Element_Array) return Point is
   begin
      case Data'Length is
         when 65 =>
            if Data (Data'First) /= 16#04# then
               raise Encoding_Error with "Invalid uncompressed point encoding";
            end if;
            declare
               P : constant Point
                 := (X => Fe_From_Bytes (Data (Data'First + 1 .. Data'First + 32)),
                     Y => Fe_From_Bytes (Data (Data'First + 33 .. Data'Last)),
                     Z => Fe_One);
            begin
               if not Point_On_Curve (P) then
                  raise Encoding_Error with "Point is not on the P-256 curve";
               end if;
               return P;
            end;
         when 33 =>
            if Data (Data'First) not in 16#02# | 16#03# then
               raise Encoding_Error with "Invalid compressed point encoding";
            end if;
            declare
               X    : constant Fe := Fe_From_Bytes (Data (Data'First + 1 .. Data'Last));
               X2   : constant Fe := Fe_Sqr (X);
               Rhs  : constant Fe := Fe_Add (Fe_Sub (Fe_Mul (X2, X),
                                                    Fe_Add (X, Fe_Add (X, X))),
                                           B_Mont);
               Y    : Fe := Limbs.Mont_Exp (Rhs, P_Plus_1_Div_4, P_Ctx);
               Yn   : Limbs8;
               Xb   : Ada.Streams.Stream_Element_Array (1 .. 32);
            begin
               if Fe_Sqr (Y) /= Rhs then
                  raise Encoding_Error with "Point is not on the P-256 curve";
               end if;
               Yn := Limbs.From_Mont (Y, P_Ctx);
               if (Yn (0) and 1) /= (if Data (Data'First) = 16#03# then 1 else 0) then
                  Y := Fe_Sub (Fe_Zero, Y);
               end if;
               Limbs8_To_Bytes (Limbs.From_Mont (X, P_Ctx), Xb);  --  keep X as decoded
               return (X => X, Y => Y, Z => Fe_One);
            end;
         when others =>
            raise Encoding_Error with "Invalid point encoding length";
      end case;
   end Point_Decode;

end Util.Encoders.P256;
