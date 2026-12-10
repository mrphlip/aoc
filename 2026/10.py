#!/usr/bin/python
from aocimports import *
import multiprocessing

dat = """\
#################################
#@..#...#@..#...#@....#.#@......#
[...]"""

#dat = "###################\n#@#...#@....#@....#\n#.#.#.#.###.#.#####\n#...#.#.#.#.#.#...#\n#.#####.#.#.#.#.#.#\n#....S#...#S#...#S#\n###################\n\n#########################\n#@..#.#@....#@..#.#@....#\n#.###.#.#####.#.#.#####.#\n#.....#.#...#.#.#.#.#...#\n#####.#.#.###.###.#.#.###\n#....S#....S#....S#....S#\n#########################\n\n#########################\n#@..#...#@....#.#@......#\n#.#.#.#.#.#####.#.#.#####\n#.#...#.#.#.....#.#.....#\n#.#######.#.###.#.#####.#\n#...#...#.#...#.#.#...#.#\n#.#.#.###.###.#.#.###.#.#\n#.#....S#.....#S#...#..S#\n#########################"

dat = [i.split("\n") for i in dat.split("\n\n")]

alldistmaps = []

def part1(maze):
	cy = len(maze)
	cx = len(maze[0])
	starts = [(x,y) for y,row in enumerate(maze) for x,c in enumerate(row) if c == '@']
	ends = [(x,y) for y,row in enumerate(maze) for x,c in enumerate(row) if c == 'S']
	tot = 0
	distmaps = {}
	for (sx, sy), (ex, ey) in zip(starts, ends):
		distmap = dijkstra_grid((ex,ey), cx, cy, lambda x, y: maze[y][x] != '#')
		tot += distmap[sx, sy][0]
		distmaps.update(distmap)
	alldistmaps.append(distmaps)
	return tot

def part2(maze, distmaps):
	cy = len(maze)
	cx = len(maze[0])
	starts = tuple((x,y) for y,row in enumerate(maze) for x,c in enumerate(row) if c == '@')
	ends = tuple((x,y) for y,row in enumerate(maze) for x,c in enumerate(row) if c == 'S')
	allowed = {(x, y) for y,row in enumerate(maze) for x,c in enumerate(row) if c != '#'}
	def stepall(locs, dir):
		dx, dy = dir
		for x, y in locs:
			nx, ny = x + dx, y + dy
			if (nx,ny) in allowed:
				yield nx, ny
			else:
				yield x, y
	def neighbours(locs):
		for i in [(-1, 0), (0, -1), (0, 1), (1, 0)]:
			next = tuple(stepall(locs, i))
			if next != locs:
				yield next, 1
	def heuristic(locs):
		return max(distmaps[x,y][0] for x, y in locs)
	distmap = dijkstra(starts, neighbours, target=ends, heuristic=heuristic)
	return distmap[ends][0]

n = 1
for i in dat:
	x = part1(i)
	print("  ", x)
	n *= x
print(n)
print()

n = 1
for i, j in zip(dat, alldistmaps):
	x = part2(i, j)
	print("  ", x)
	n *= x
print(n)

#def inthread(n, q):
#	x = part2(dat[n], alldistmaps[n])
#	print("  ", n, x)
#	q.put(x)
#q = multiprocessing.Queue()
#threads = [multiprocessing.Process(target=inthread, args=(i, q)) for i in range(len(dat))]
#for th in threads:
#	th.start()
#for th in threads:
#	th.join()
#results = [q.get() for i in range(len(dat))]
#print(prod(results))
