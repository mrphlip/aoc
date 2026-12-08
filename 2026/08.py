#!/usr/bin/python
from aocimports import *

seed = [...]
pwstart = [...]
pwlen = [...]

#seed, pwstart, pwlen = "abcde", 60, 8

def part1():
	n = 1
	pw = seed
	while len(pw) < pwstart + pwlen:
		pw += pw[n-1:2*n-1][::-1]
		n += 1
	return pw[pwstart-1:pwstart+pwlen-1]

#print(part1())

def detriangle(n):
	return (isqrt(8*n + 1) + 1) // 2

def getchar(pos):
	while pos >= len(seed):
		step = detriangle(pos - len(seed))
		steppos = pos - len(seed) - step*(step-1)//2
		pos = 2 * step - 2 - steppos
	return seed[pos]

def part2(ofs):
	return "".join(getchar(pwstart + ofs + i - 1) for i in range(pwlen))

print(part2(0))
print(part2(100000000000000))
