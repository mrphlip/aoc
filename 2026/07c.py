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

all = {i[0] for i in is_at} | {i[0] for i in is_from} | {i[3] for i in is_from} | {i[0] for i in is_between} | {i[1] for i in is_between} | {i[2] for i in is_between}

all = list(all)
all.sort()
varix = {v: i for i, v in enumerate(all)}

mat = []
vec = []
for k, x, y in is_at:
	row = [Fraction(0)] * len(all)
	row[varix[k]] = Fraction(1)
	mat.append(row)
	vec.append(Vector(Fraction(x), Fraction(y)))
for k, x, y, a in is_from:
	row = [Fraction(0)] * len(all)
	row[varix[k]] = Fraction(1)
	row[varix[a]] = Fraction(-1)
	mat.append(row)
	vec.append(Vector(Fraction(x), Fraction(y)))
for k, a, b in is_between:
	row = [Fraction(0)] * len(all)
	row[varix[k]] = Fraction(2)
	row[varix[a]] = Fraction(-1)
	row[varix[b]] = Fraction(-1)
	mat.append(row)
	vec.append(Vector(Fraction(0), Fraction(0)))

mat = Matrix(mat)
vec = Vector(vec)

solvemat, solvevec, colpos, is_solved = mat.reduce(vec)
def printsoln(var):
	if var not in varix:
		print(f"{var} isn't in this puzzle")
	elif colpos[varix[var]] is None:
		print(f"{var} is not solvable")
	elif any(solvemat[colpos[varix[var]]][i] != (1 if i == varix[var] else 0) for i in range(solvemat.width)):
		print(f"{var} is not unique: {solvemat[colpos[varix[var]]]}")
	else:
		x, y = solvevec[colpos[varix[var]]]
		print(f"{var} = {x},{y}")
printsoln("SHOVEL")
#printsoln("G")
#printsoln("H")
printsoln("X")
