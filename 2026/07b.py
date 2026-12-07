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

with open("07.pl", "w") as fp:
	print(":- use_module(library(clpfd)).", file=fp)
	print("eval(SHOVEL_X, SHOVEL_Y, X_X, X_Y) :-", file=fp)
	for k, x, y in is_at:
		print(f"  {k}_X #= {x},", file=fp)
		print(f"  {k}_Y #= {y},", file=fp)
	for k, x, y, a in is_from:
		print(f"  {k}_X #= {a}_X + {x},", file=fp)
		print(f"  {k}_Y #= {a}_Y + {y},", file=fp)
	for k, a, b in is_between:
		print(f"  {k}_X * 2 #= {a}_X + {b}_X,", file=fp)
		print(f"  {k}_Y * 2 #= {a}_Y + {b}_Y,", file=fp)
	print(f"  true.", file=fp)
