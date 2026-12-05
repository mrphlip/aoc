#!/usr/bin/python
from aocimports import *

dat = ["4", "*9", [...], "oct", "bksp"]

#dat = ["9", "*9", "/2", "1->9", "oct", "bksp"]

def resolve(s, start=0):
	a = start
	for i in s:
		if len(i) == 1:
			a = a * 10 + int(i)
		elif i[0] == '*':
			a *= int(i[1:])
		elif i[0] == '/':
			a //= int(i[1:])
		elif i[1:3] == '->':
			a = int(str(a).replace(i[0],i[3]))
		elif i == 'oct':
			a = int(octal(a))
		elif i == 'bksp':
			a //= 10
	return a

def octal(n):
	if n == 0:
		return '0'
	a = []
	while n:
		a.append(str(n % 8))
		n //= 8
	return ''.join(a[::-1])

def opts(maxlen):
	for i in range(maxlen+1):
		yield from product(dat, repeat=i)

vals = {resolve(i) for i in opts(3)}
print(sum(vals))

todo = {0}
seen = set()
while todo:
	a = next(iter(todo))
	todo.remove(a)
	seen.add(a)
	for i in dat:
		newa = resolve([i], a)
		if newa < 10000 and newa not in seen:
			todo.add(newa)

print(sum(seen))
