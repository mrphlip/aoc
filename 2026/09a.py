#!/usr/bin/python
from aocimports import *

dat = """\
#..#...[...]"""

#dat = "...#..\n......\nF...F.\nL..7..\n......\n...#.."

dat = dat.split("\n")
CY = len(dat)
CX = len(dat[0])

traces = {
	'|': [(0,-1),(0,1)],
	'-': [(-1,0),(1,0)],
	'F': [(1,0),(0,1)],
	'7': [(-1,0),(0,1)],
	'L': [(1,0),(0,-1)],
	'J': [(-1,0),(0,-1)],
}
revtraces = {tuple(v):k for k,v in traces.items()}
neighbours = [(-1,0),(1,0),(0,-1),(0,1)]

grid = {(x,y):c for y,row in enumerate(dat) for x,c in enumerate(row)}

def resolve(x, y):
	required = []
	allowed = []
	for dx, dy in neighbours:
		n = grid.get((x+dx,y+dy), '#')
		if n in traces and (-dx, -dy) in traces[n]:
			required.append((dx,dy))
			allowed.append((dx,dy))
		elif n == '.':
			allowed.append((dx,dy))
	if len(required) == 2:
		return revtraces[tuple(required)]
	elif len(allowed) == 2:
		return revtraces[tuple(allowed)]
	else:
		return None

def resolveall():
	while True:
		did_any = False
		for y in range(CY):
			for x in range(CX):
				if grid[x,y] == '.':
					new = resolve(x, y)
					if new:
						grid[x,y] = new
						did_any = True
		if not did_any:
			break

def printgrid():
	for y in range(CY):
		for x in range(CX):
			print(grid[x,y], end='')
		print()

def price():
	prices = {"|": 2, "-": 3, "F": 5, "7": 7, "L": 11, "J": 13}
	price = 0
	for y in range(CY):
		for x in range(CX):
			price += prices.get(grid[x,y], 0) * (1 + y + x*1000)
	return price

resolveall()
#printgrid()
print(price())
