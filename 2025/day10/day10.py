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

# BFS

def switch(status, button):
    return [status[i]*button[i] for i in range(len(status))]

count = 0
for i in range(len(indicators)):
    aim = indicators[i]
    bs = buttons[i]

    start = [-1] * len(aim)
    
    queue = [(start, b, 1) for b in bs]
    while True:
        curr, button, presses = queue.pop(0)
        res = switch(curr,button)
        if res == aim: 
            count += presses
            #print('#', presses)
            break
        
        queue += [(res, b, presses+1) for b in bs]
        #print(queue)

print(queue)