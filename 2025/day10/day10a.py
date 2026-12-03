import z3

with open('input.txt', 'r') as f:
    machines = f.read().splitlines()

indicators = []
buttons = []
# 1 IS ON
for machine in machines:
    split = machine.split(' ')
    
    indicator = [1 if s == '#' else -1 for s in split[0][1:-1]]
    indicators.append(indicator)

    b = []
    for i in range(1, len(split)-1):
        button = [int(n) for n in split[i][1:-1].split(',')]
        b.append([-1 if j in button else 1 for j in range(len(indicator))])
    
    buttons.append(b)

