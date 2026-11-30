all: html excel

html:
	../icd-generator.py -t html --root ASW-TELECOMMAND --root ASW-TELEMETRY -o pus.html ccsds-space-packet.asn Flight_Software-ASW.asn foo.asn ccsds-space-packet.acn Flight_Software-ASW.acn foo.acn
	../icd-generator.py -t html -o lidar.html --root Packet lidar.asn lidar.acn
	../icd-generator.py -t html -o field-rename.html field-rename.asn
	../icd-generator.py -t html -o optional.html optional.asn optional.acn

excel:
	../icd-generator.py -t excel --root ASW-TELECOMMAND --root ASW-TELEMETRY -o pus.xlsx ccsds-space-packet.asn Flight_Software-ASW.asn foo.asn ccsds-space-packet.acn Flight_Software-ASW.acn foo.acn
	../icd-generator.py -t excel -o lidar.xlsx --root Packet lidar.asn lidar.acn
	../icd-generator.py -t excel -o field-rename.xlsx field-rename.asn
	../icd-generator.py -t excel -o optional.xlsx optional.asn optional.acn

clean:
	rm -f pus.html lidar.html field-rename.html pus.xlsx lidar.xlsx field-rename.xlsx optional.xlsx optional.html
