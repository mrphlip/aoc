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

if 1:
	froms = {(a,b):Vector(x,y) for a,x,y,b in is_from} | {(b,a):Vector(-x,-y) for a,x,y,b in is_from}
	while True:
		did_any = False
		for a,b in list(froms):
			for c,d in list(froms):
				if b == c and (a,d) not in froms:
					froms[a,d] = froms[a,b] + froms[c,d]
					froms[d,a] = -froms[a,b] - froms[c,d]
					did_any = True
		for k,a,b in is_between:
			if (k,a) in froms and ((k,b) not in froms or (a,b) not in froms):
				froms[b, k] = froms[k, a]
				froms[k, b] = -froms[k, a]
				froms[b, a] = 2*froms[k, a]
				froms[a, b] = -2*froms[k, a]
				did_any = True
			elif (k,b) in froms and ((k,a) not in froms or (a,b) not in froms):
				x, y = froms[k, b]
				froms[a, k] = froms[k, b]
				froms[k, a] = -froms[k, b]
				froms[a, b] = 2*froms[k, b]
				froms[b, a] = -2*froms[k, b]
				did_any = True
			elif (a,b) in froms and ((k,a) not in froms or (k,b) not in froms):
				froms[a, k] = froms[a, b]//2
				froms[k, a] = -(froms[a, b]//2)
				froms[k, b] = froms[a, b]//2
				froms[b, k] = -(froms[a, b]//2)
				did_any = True
		if not did_any:
			break
		print("!")
	is_from = [(a,x,y,b) for (a,b),(x,y) in froms.items() if a < b]

pos = {}
for k, x, y in is_at:
	pos[k] = Vector(x, y)
while True:
	did_any = False
	for k, x, y, r in is_from:
		if r in pos and k not in pos:
			pos[k] = pos[r] + Vector(x, y)
			did_any = True
		elif k in pos and r not in pos:
			pos[r] = pos[k] - Vector(x, y)
			did_any = True
	for k, a, b in is_between:
		if k not in pos and a in pos and b in pos:
			pos[k] = (pos[a] + pos[b]) // 2
			did_any = True
		if k in pos and a not in pos and b in pos:
			pos[a] = 2 * pos[k] - pos[b]
			did_any = True
		if k in pos and a in pos and b not in pos:
			pos[b] = 2 * pos[k] - pos[a]
			did_any = True
	if not did_any:
		break

all = {i[0] for i in is_at} | {i[0] for i in is_from} | {i[3] for i in is_from} | {i[0] for i in is_between} | {i[1] for i in is_between} | {i[2] for i in is_between}
missing = all - pos.keys()
if missing:
	print(sorted(missing))

#x, y = pos["SHOVEL"]
#print(f"{x},{y}")
#x, y = pos["X"]
#print(f"{x},{y}")


print(len(all))
print(len(pos))
print(len(missing))

needed = set()
anchors = set()
todo = {"X"}
seen = set()
rules = set()
while todo:
	a = next(iter(todo))
	todo.remove(a)
	if a in seen:
		continue
	seen.add(a)
	if a in pos:
		anchors.add(a)
		continue
	needed.add(a)
	for i in is_from:
		if i[0] == a:
			todo.add(i[3])
			rules.add(("from", *i))
		elif i[3] == a:
			todo.add(i[0])
			rules.add(("from", *i))
	for i in is_between:
		if i[0] == a:
			todo.add(i[1])
			todo.add(i[2])
			rules.add(("between", *i))
		elif i[1] == a:
			todo.add(i[0])
			todo.add(i[2])
			rules.add(("between", *i))
		elif i[2] == a:
			todo.add(i[0])
			todo.add(i[1])
			rules.add(("between", *i))
print(len(needed))
print(anchors)
print(len(rules))

if 0:
	#dots = set(tuple(p) for p in pos.values())
	SCALE=20
	dots = set((p[0]//SCALE, p[1]//SCALE) for p in pos.values())

	minx = min(p[0] for p in dots)
	maxx = max(p[0] for p in dots)
	miny = min(p[1] for p in dots)
	maxy = max(p[1] for p in dots)
	print(minx, maxx, miny, maxy)
	with open("07.pbm", "w") as fp:
		fp.write("P1\n")
		fp.write(f"{maxx-minx+1} {maxy-miny+1}\n")
		for y in range(miny, maxy+1):
			for x in range(minx, maxx+1):
				if (x, y) in dots:
					fp.write("1 ")
				else:
					fp.write("0 ")
			fp.write("\n")
