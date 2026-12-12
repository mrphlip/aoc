#!/usr/bin/python
from aocimports import *

dat = """\
Room "2":

H2Th2cfM2bmVGTGqmch
[...]"""

dat = 'Room "T":\n\n92tt9\n2929t\nTTt2T\nttt29\n99t9t\n\n##.##\n##..#\n..#..\n#...#\n##.##\n\n\nRoom "t":\n\nt9tt9\n9t2tt\nt9t9t\ntt22t\n9tt29\n\n##.##\n##..#\n..#..\n#..##\n##.##\n\n\nRoom "9":\n\n92229\nttt9t\nt2ttt\nt9t29\n9tt9t\n\n##.##\n###.#\n..#..\n#.###\n##.##\n\n\nRoom "2":\n\n92299\n222t2\n222t2\n9t222\n29229\n\n##.##\n#..##\n..#..\n##..#\n##.##'

def parse_room(r):
	global CX, CY
	r, a, b = r.split("\n\n")
	r = r.split('"')[1]
	a = a.split("\n")
	b = {(x,y) for y,row in enumerate(b.split("\n")) for x,c in enumerate(row) if c == '.'}
	CY = len(a)
	CX = len(a[0])
	assert CX == CY
	return r, (a, b)

dat = dict(parse_room(r) for r in dat.split("\n\nRoom"))

@cache
def cross(room, depth):
	if depth == 0:
		return cross_basic(room)
	else:
		return cross_recurse(room, depth)

def cross_basic(room):
	res = defaultdict(dict)
	entrances = [('u', CX//2,0), ('l', 0,CY//2), ('r', CX-1,CY//2), ('d', CX//2,CY-1)]
	for ed, ex, ey in entrances:
		distmap = dijkstra_grid((ex,ey), CX, CY, lambda x, y: (x, y) in dat[room][1])
		for td, tx, ty in entrances:
			if ed != td and (tx, ty) in distmap:
				res[ed,0][td,0] = distmap[tx,ty][0] + 1
				res[td,0][ed,0] = distmap[tx,ty][0] + 1
	return res

dirs = {"u": {0,-1}, "l": (-1,0), "r": (1,0), "d": (0,1)}
opposite = {"u": "d", "l": "r", "r": "l", "d": "u"}

def iterents():
	for x in range(CX):
		yield 'u', x, x, 0
	for y in range(CY):
		yield 'l', y, 0, y
	for y in range(CY):
		yield 'r', y, CX-1, y
	for x in range(CX):
		yield 'd', x, x, CY-1

def cross_recurse(room, depth):
	grid = dat[room][0]
	children = {c for row in grid for c in row}
	children = {c: cross(c, depth - 1) for c in children}
	res = defaultdict(dict)
	def neighbours(p):
		px, py, pd, pn = p
		if px == -1 or py == -1 or px == CX or py == CY:
			return
		for (td, tn), dist in children[grid[py][px]][pd, pn].items():
			sx, sy = dirs[td]
			tx = px + sx
			ty = py + sy
			yield (tx, ty, opposite[td], tn), dist
	subentcount = CX ** (depth - 1)
	for ed, eix, ex, ey in iterents():
		for en in (rn for rd, rn in children[grid[ey][ex]].keys() if rd == ed):
			distmap = dijkstra((ex, ey, ed, en), neighbours)
			for td, tix, tx, ty in iterents():
				for tn in (rn for rd, rn in children[grid[ty][tx]].keys() if rd == td):
					if (td,tn) != (ed,en):
						sx, sy = dirs[td]
						t = (tx+sx, ty+sy, opposite[td], tn)
						if t in distmap:
							res[ed,eix*subentcount+en][td,tix*subentcount+tn] = distmap[t][0]
							res[td,tix*subentcount+tn][ed,eix*subentcount+en] = distmap[t][0]
	return res

def solve(room, depth):
	# precomputing
	for d in range(depth+1):
		print(d, end=" ")
		for r in dat.keys():
			print(f"{r}:{sum(len(i) for i in cross(r, d).values()) // 2}", end=" ")
		print()

	res = cross(room, depth)
	return min(
		dist
		for (ed, en), sect in res.items()
		if ed == 'l'
		for (td, tn), dist in sect.items()
		if td == 'r'
	) - 1


print(solve("T", 9))

