#!/usr/bin/python
from aocimports import *

dat = """\
505
640
[...]
"""

dat = [int(i) for i in dat.split()]

counts = Counter(dat)
counts = list(counts.items())
counts.sort(key=lambda x:x[1])
print(prod(i[0] for i in counts[-3:]))
print(prod(i[0] for i in counts[:3]))
