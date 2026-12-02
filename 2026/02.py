#!/usr/bin/python
from aocimports import *

dat = "vgrgb[...]"

#dat = "rybryb"

c = "roygbv"
c_ = {x:i for i,x in enumerate(c)}

n = 0
for x in dat:
	n += (c_[x] - n - 1) % 6 + 1
print(n)

ctr = Counter(dat)
ctr = {c_[k]:v for k,v in ctr.items()}
n = 0
last = 6
for k in [0,5,4,3,2,1]:
	v = ctr.get(k)
	if v:
		n += (k - last - 1) % 6 + 1
		n += 6 * (v - 1)
		last = k
print(n)
