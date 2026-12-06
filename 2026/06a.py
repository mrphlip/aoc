#!/usr/bin/python
from aocimports import *

dat = [
	(276,86,422),
	(793,1342,1059,623),
	[...]
]

#dat = [(7,8),(6,9,8),(1,4,6),(5,7,6,2),(9,2,4),(3,1),(8,3),]

conns = set()
neighbours = defaultdict(set)
for i, *rest in dat:
	for j in rest:
		conns.add((i, j))
		conns.add((j, i))
		neighbours[i].add(j)
		neighbours[j].add(i)

firstcorner = next(iter(k for k, v in neighbours.items() if len(v) == 2))
loc = {firstcorner: (0,0)}
revloc = {(0,0): firstcorner}
# first row
i = firstcorner
x = 0
while True:
	i = next(iter(k for k in neighbours[i] if k not in loc and len(neighbours[k]) < 4))
	x += 1
	loc[i] = (x, 0)
	revloc[x, 0] = i
	if len(neighbours[i]) == 2:
		break
CX = x + 1

y = 0
while len(loc) < len(neighbours):
	for x in range(CX):
		i = revloc[x, y]
		i = next(iter(k for k in neighbours[i] if k not in loc))
		loc[i] = (x, y + 1)
		revloc[x, y + 1] = i
	y += 1
CY = y + 1

print(revloc[CX//2,CY//2])

targets = [
	(1, 47, 30),
	(2, 29, 59),
	(3, 56, 35),
]
mat = []
vec = []
for i, tx, ty in targets:
	px, py = loc[i]
	# tx = a*px + b*py + c
	mat.append((px, py, 1, 0, 0, 0))
	vec.append(tx)
	# ty = d*px + e*py + f
	mat.append((0, 0, 0, px, py, 1))
	vec.append(ty)
mat = Matrix([map(Fraction, row) for row in mat])
vec = Vector(map(Fraction, vec))
a, b, c, d, e, f = mat.solve(vec)
px, py = loc[2026]
tx = a*px + b*py + c
ty = d*px + e*py + f
print(f"{tx},{ty}")
