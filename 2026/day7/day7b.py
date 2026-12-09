from functools import lru_cache
from random import choice
import z3

with open('input.txt', 'r') as f:
    inp = f.read().splitlines()

POSITION = 0
BETWEEN  = 1
FROM     = 2

instructions = {}

s = z3.Solver()

rules = []

for line in inp:
    lore = line.split(' ')
    name = lore[0]
    if 'at' in lore:
        x, y = lore[-1].split(',')
        s.add(z3.Real(name+'_x') == z3.RealVal(float(x)), 
              z3.Real(name+'_y') == z3.RealVal(float(y)))

        #instructions[name] = [(0, x, y)]
    elif 'between' in lore:

        s.add(z3.Real(name+'_x') == (z3.Real(lore[-3]+'_x') + z3.Real(lore[-1]+'_x')) / 2,
              z3.Real(name+'_y') == (z3.Real(lore[-3]+'_y') + z3.Real(lore[-1]+'_y')) / 2)

        # if name in instructions:
        #     instructions[name] = (1, lore[-3], lore[-1])

        # instructions[lore[-3]+'1'] = (3, name, lore[-1])
        # instructions[lore[-1]+'1'] = (3, name, lore[-3])

    elif 'from' in lore:
        dx, dy = lore[2].split(',')

        s.add(z3.Real(name+'_x') == z3.RealVal(float(dx)) + z3.Real(lore[-1]+'_x'),
              z3.Real(name+'_y') == z3.RealVal(float(dy)) + z3.Real(lore[-1]+'_y'))

print(s.check())
m = s.model()
print(m[z3.Real('X_x')])
print(m[z3.Real('X_y')])