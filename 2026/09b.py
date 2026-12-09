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
revtraces = {tuple(v_):k for k,v in traces.items() for v_ in [v, v[::-1]]}
neighbours = [(-1,0),(1,0),(0,-1),(0,1)]

grid = {(x,y):c for y,row in enumerate(dat) for x,c in enumerate(row)}

def find_connected():
	global pieces, connpieces, piecemax
	pieces = {}
	connpieces = {}
	todo = {(x,y) for (x,y),c in grid.items() if c != '#' and c != '.'}
	piecemax = 0
	while todo:
		x, y = next(iter(todo))
		pieces[piecemax] = set()
		piecetodo = {(x, y)}
		while piecetodo:
			x, y = next(iter(piecetodo))
			todo.remove((x,y))
			piecetodo.remove((x, y))
			pieces[piecemax].add((x,y))
			connpieces[x, y] = piecemax
			for dx, dy in traces[grid[x,y]]:
				if (x+dx,y+dy) in todo:
					piecetodo.add((x+dx,y+dy))
		piecemax += 1
find_connected()

def set_trace(x, y, c):
	global piecemax
	neighbourpieces = {connpieces[x+dx,y+dy] for dx,dy in traces[c] if (x+dx,y+dy) in connpieces}
	if len(neighbourpieces) == 2:
		a, b = neighbourpieces
		for i in pieces[b]:
			connpieces[i]  = a
		pieces[a] = pieces[a] | pieces[b]
		del pieces[b]
		pieces[a].add((x,y))
		connpieces[x,y] = a
	elif len(neighbourpieces) == 1:
		a, = neighbourpieces
		pieces[a].add((x,y))
		connpieces[x,y] = a
	else:
		pieces[piecemax] = {(x, y)}
		connpieces[x,y] = piecemax
		piecemax += 1
	grid[x,y] = c

def check_neighbours(x, y):
	required = []
	allowed = []
	for dx, dy in neighbours:
		n = grid.get((x+dx,y+dy), '#')
		if n in traces and (-dx, -dy) in traces[n]:
			required.append((dx,dy))
		elif n == '.':
			allowed.append((dx,dy))
	return required, allowed

def resolve(x, y, part2=False):
	required, allowed = check_neighbours(x, y)

	if part2:
		if required and allowed:
			req_pieces = {connpieces[x+dx,y+dy] for dx,dy in required}
			newallowed = []
			for dx, dy in allowed:
				nreq, nallow = check_neighbours(x+dx, y+dy)
				nreq_pieces = {connpieces[x+dx+dx2,y+dy+dy2] for dx2,dy2 in nreq}
				if not (req_pieces & nreq_pieces):
					newallowed.append((dx, dy))
			allowed = newallowed

	if len(required) == 2:
		return revtraces[tuple(required)]
	elif len(required) + len(allowed) == 2:
		return revtraces[tuple(required + allowed)]
	else:
		return None

def resolveall(part2=False):
	while True:
		did_any = False
		for y in range(CY):
			for x in range(CX):
				if grid[x,y] == '.':
					new = resolve(x, y, part2)
					if new:
						set_trace(x, y, new)
						did_any = True
		if not did_any:
			break

def printgrid():
	for y in range(CY):
		for x in range(CX):
			print(grid[x,y], end='')
		print()

def price(part2=False):
	prices = {"|": 2, "-": 3, "F": 5, "7": 7, "L": 11, "J": 13}
	price = 0
	for y in range(CY):
		for x in range(CX):
			if part2 and grid[x,y] == '.':
				return "Still unsolved"
			price += prices.get(grid[x,y], 0) * (1 + y + x*1000)
	return price

resolveall()
#printgrid()
print(price())
resolveall(True)
#printgrid()
print(price(True))
