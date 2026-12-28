with Ada.Text_IO; use Ada.Text_IO;
package body Wire_Util is
   use type Asn1Byte;
   function Img (V : Long_Long_Integer) return String is
     (Long_Long_Integer'Image (V) ((if V < 0 then 1 else 2) .. Long_Long_Integer'Image (V)'Last));

   function Hex (S : Stream) return String is
      D : constant String := "0123456789ABCDEF";
      N : constant Natural := (S.Current_Bit_Pos + 7) / 8;
      R : String (1 .. 2 * N);
   begin
      for I in 0 .. N - 1 loop
         R (2 * I + 1) := D (Integer (S.Buffer (S.Buffer'First + I) / 16) + 1);
         R (2 * I + 2) := D (Integer (S.Buffer (S.Buffer'First + I) mod 16) + 1);
      end loop;
      return R;
   end Hex;

   procedure Put_Row (Row : String; R : ASN1_RESULT; S : Stream; Code_Name : String) is
   begin
      if R.Success then
         Put_Line ("E " & Row & " 1 " & Img (Long_Long_Integer (S.Current_Bit_Pos)) & " " & Hex (S));
      else
         Put_Line ("E " & Row & " 0 " & Code_Name & " " & Img (Long_Long_Integer (S.Current_Bit_Pos)));
      end if;
   end Put_Row;
end Wire_Util;
