#!/usr/bin/python
from aocimports import *

dat = [
	(-129989700727694, "-", "acc", "<", -65207768133879),
	("acc", "+", 867),
	(-39791780044706, "-", "acc"),
	[...]
]

#dat = [("acc","+",48,"<",460),(1538,"-","acc"),(2109,"-","acc",">",1055),("acc","+",513),("acc","+",-8,">",1554),(3937,"-","acc"),(4773,"-","acc",">",2385),("acc","+",1,">",2380),(4765,"-","acc","<",2382),("acc","+",-1,"<",2384),(4769,"-","acc","<",2385),("acc","+",-359)]

def eval(acc):
	for line in dat:
		if len(line) == 5:
			if (line[3] == "<" and acc >= line[4]) or (line[3] == ">" and acc <= line[4]):
				continue
		if line[1] == "+":
			assert line[0] == "acc"
			acc += line[2]
		elif line[1] == "-":
			assert line[2] == "acc"
			acc = line[0] - acc
		else:
			raise ValueError("unrecognised")
	return acc

print(eval(2026))

def uneval(acc):
	acc = {acc}
	for line in dat[::-1]:
		if line[1] == "+":
			nextacc = {i - line[2] for i in acc}
		elif line[1] == "-":
			nextacc = {line[0] - i for i in acc}
		if len(line) == 5:
			if line[3] == "<":
				nextacc = {i for i in nextacc if i < line[4]} | {i for i in acc if i >= line[4]}
			else:
				nextacc = {i for i in nextacc if i > line[4]} | {i for i in acc if i <= line[4]}
		acc = nextacc
	return acc

def uneval2(acc):
	acc = Ranges([(acc,acc+1)])
	for ix, line in enumerate(dat[::-1]):
		if line[1] == "+":
			nextacc = Ranges((i-line[2], j-line[2]) for i,j in acc)
		elif line[1] == "-":
			nextacc = Ranges((line[0]-j+1, line[0]-i+1) for i,j in acc)
		if len(line) == 5:
			if line[3] == "<":
				nextacc = (nextacc & Ranges([(-inf, line[4])])) | (acc & Ranges([(line[4], inf)]))
			else:
				nextacc = (nextacc & Ranges([(line[4]+1, inf)])) | (acc & Ranges([(-inf, line[4]+1)]))
		acc = nextacc
	return acc

print(len(uneval2(2026)))
