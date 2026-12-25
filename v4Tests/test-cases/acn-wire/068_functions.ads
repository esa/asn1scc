--  acn-wire/068: the functions of 068.acn (copied as functions068.ads)
with adaasn1rtl;
with adaasn1rtl.encoding;
with WIRE068;
package Functions068 is
   procedure enc_f
     (val    : WIRE068.T;
      start1 : adaasn1rtl.encoding.BitStreamPtr;
      pos    : WIRE068.T_extension_function_positions;
      bs     : in out adaasn1rtl.encoding.Bitstream);
   function dec_f
     (val    : WIRE068.T;
      start1 : adaasn1rtl.encoding.BitStreamPtr;
      pos    : WIRE068.T_extension_function_positions;
      bs     : in out adaasn1rtl.encoding.Bitstream) return adaasn1rtl.ASN1_RESULT;
   procedure enc_w
     (val    : WIRE068.W;
      start1 : adaasn1rtl.encoding.BitStreamPtr;
      pos    : WIRE068.W_extension_function_positions;
      bs     : in out adaasn1rtl.encoding.Bitstream);
   function dec_w
     (val    : WIRE068.W;
      start1 : adaasn1rtl.encoding.BitStreamPtr;
      pos    : WIRE068.W_extension_function_positions;
      bs     : in out adaasn1rtl.encoding.Bitstream) return adaasn1rtl.ASN1_RESULT;
end Functions068;
