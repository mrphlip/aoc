#!/usr/bin/python
from aocimports import *

dat = """\
..#...[...]"""

#dat = "#.#.#\n.....\n#.#.#\n.....\n#.#.#"
#dat = "#.###\n.##.#\n##.##\n.#.#.\n.##.#"

dat = dat.split("\n")
CX = len(dat[0])
CY = len(dat)
dat = {(x,y) for y,row in enumerate(dat) for x,c in enumerate(row) if c == '#'}

n = 0
for y1 in range(CY):
	for x1 in range(CX):
		if (x1, y1) not in dat:
			continue
		for y2 in range(y1+1, CY):
			if (x1, y2) not in dat:
				continue
			#for x2 in range(x1+1, CX):
			x2 = x1 + (y2 - y1)
			if (x2, y1) not in dat:
				continue
			if (x2, y2) not in dat:
				continue
			n += 1
print(n)

n = 0
for (x1, y1), (x2, y2) in permutations(dat, 2):
	dx = x2 - x1
	dy = y2 - y1
	x3 = x2 + dy
	y3 = y2 - dx
	x4 = x3 - dx
	y4 = y3 - dy
	if (x3, y3) in dat and (x4, y4) in dat:
		n += 1
assert n % 4 == 0
print(n // 4)
