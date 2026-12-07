#!/usr/bin/python
from aocimports import *

is_at = [
	("BJQ", 15597,19337),
	("CHNJ", 16562,19471),
	[...]
]
is_from = [
	("MMPNT",-73,+118,"BNPCG"),
	("FT",+122,-252,"DNK"),
	[...]
]
is_between = [
	("PJ","VWKJR","MJQTNJ"),
	("DQCD","CGKJTP","FVBWW"),
	[...]
]

#is_at = [("A",10606,13707),("E",10379,13888),("F",9960,13817)]; is_from = [("B",+17,-161,"A"),("C",-91,+60,"D"),("G",+0,-0,"H"),]; is_between=[("SHOVEL","F","C"),("D","E","B"),]

pos = {}
for k, x, y in is_at:
	pos[k] = Vector(x, y)
while True:
	did_any = False
	for k, x, y, r in is_from:
		if r in pos and k not in pos:
			pos[k] = pos[r] + Vector(x, y)
			did_any = True
	for k, a, b in is_between:
		if k not in pos and a in pos and b in pos:
			pos[k] = (pos[a] + pos[b]) // 2
			did_any = True
	if not did_any:
		break

x, y = pos["SHOVEL"]
print(f"{x},{y}")
