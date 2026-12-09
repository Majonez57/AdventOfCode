with open('input.txt', 'r') as f:
    inp = f.read().splitlines()

POSITION = 0
BETWEEN  = 1
FROM     = 2

instructions = {}
for line in inp:
    lore = line.split(' ')
    name = lore[0]
    if 'at' in lore:
        x, y = lore[-1].split(',')
        instructions[name] = (0, x, y)
    elif 'between' in lore:
        instructions[name] = (1, lore[-3], lore[-1])
    elif 'from' in lore:
        dx, dy = lore[2].split(',')
        instructions[name] = (2, (dx, dy), lore[-1])

def resolve(ins, goal):
    line = ins[goal]
    if line[0] == 0:
        return line[1],line[2]
    elif line[0] == 1:
        ax, ay = resolve(ins, line[1])
        bx, by = resolve(ins, line[2])
        x = (float(ax)+float(bx))/2
        y = (float(ay)+float(by))/2
        return str(x),str(y)
    elif line[0] == 2:
        ax, ay = resolve(ins, line[2])
        bx, by = line[1]
        x = (float(ax)+float(bx))
        y = (float(ay)+float(by))
        return str(x),str(y)

print(resolve(instructions, 'X'))