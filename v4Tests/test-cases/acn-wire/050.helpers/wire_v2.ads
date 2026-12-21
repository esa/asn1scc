--  acn-wire/050 (cycle pw6): the rows of the --acn-v2 only shapes of 050v2.asn1 (body wire_v2_on.adb in the --acn-v2
--  legs, wire_v2_off.adb in the legacy ones)
package Wire_V2 is
   procedure Encode (T, Row : String; A, B : Long_Long_Integer; Found : out Boolean);
end Wire_V2;
