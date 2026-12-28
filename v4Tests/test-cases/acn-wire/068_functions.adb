with Interfaces; use type Interfaces.Unsigned_8; use type Interfaces.Unsigned_64;
with adaasn1rtl; use adaasn1rtl;
package body Functions068 is

   --  the index in the buffer of the octet at a saved position
   function Idx (P : adaasn1rtl.encoding.BitStreamPtr) return Positive is (P.Current_Bit_Pos / 8 + 1);

   function Len (pos : WIRE068.T_extension_function_positions) return Asn1Byte is
     (Asn1Byte (Idx (pos.sum) - Idx (pos.len) - 1));

   function Sum
     (start1 : adaasn1rtl.encoding.BitStreamPtr;
      pos    : WIRE068.T_extension_function_positions;
      bs     : adaasn1rtl.encoding.Bitstream) return Asn1Byte
   is
      S : Asn1Byte := 0;
   begin
      for K in Idx (start1) .. Idx (pos.sum) - 1 loop
         S := S + bs.Buffer (K);
      end loop;
      return S;
   end Sum;

   procedure enc_f
     (val    : WIRE068.T;
      start1 : adaasn1rtl.encoding.BitStreamPtr;
      pos    : WIRE068.T_extension_function_positions;
      bs     : in out adaasn1rtl.encoding.Bitstream)
   is
      pragma Unreferenced (val);
   begin
      bs.Buffer (Idx (pos.len)) := Len (pos);
      bs.Buffer (Idx (pos.sum)) := Sum (start1, pos, bs);
   end enc_f;

   function dec_f
     (val    : WIRE068.T;
      start1 : adaasn1rtl.encoding.BitStreamPtr;
      pos    : WIRE068.T_extension_function_positions;
      bs     : in out adaasn1rtl.encoding.Bitstream) return adaasn1rtl.ASN1_RESULT
   is
      pragma Unreferenced (val);
      Ok : constant Boolean :=
        bs.Buffer (Idx (pos.len)) = Len (pos) and then bs.Buffer (Idx (pos.sum)) = Sum (start1, pos, bs);
   begin
      return (Success => Ok, ErrorCode => (if Ok then 0 else 6868));
   end dec_f;

   procedure enc_w
     (val    : WIRE068.W;
      start1 : adaasn1rtl.encoding.BitStreamPtr;
      pos    : WIRE068.W_extension_function_positions;
      bs     : in out adaasn1rtl.encoding.Bitstream)
   is
      pragma Unreferenced (start1);
   begin
      bs.Buffer (Idx (pos.len)) := Asn1Byte (val.i.x + 1);
   end enc_w;

   function dec_w
     (val    : WIRE068.W;
      start1 : adaasn1rtl.encoding.BitStreamPtr;
      pos    : WIRE068.W_extension_function_positions;
      bs     : in out adaasn1rtl.encoding.Bitstream) return adaasn1rtl.ASN1_RESULT
   is
      pragma Unreferenced (start1);
      Ok : constant Boolean := bs.Buffer (Idx (pos.len)) = Asn1Byte (val.i.x + 1);
   begin
      return (Success => Ok, ErrorCode => (if Ok then 0 else 6868));
   end dec_w;

end Functions068;
