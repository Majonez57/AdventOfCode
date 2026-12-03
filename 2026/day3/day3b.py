

with open('input.txt', 'r') as f:
    data = f.read().splitlines()

indices = []
squares = 0
for row in range(0, len(data)): # Row
    # Gen indices of all '#' 
    indices.append([i for i in range(0, len(data[row])) if data[row][i] == '#'])

for x, row in enumerate(indices):
    
    for j, y in enumerate(row[:-1]):

        for x2, row2 in enumerate(indices):

            if x2 >= x: 

                for y2 in row2:
                    if y2 >= y: 
                        
                        if not (y2 == y) and (x2 == x):

                            xdiff = x2 - x
                            ydiff = y2 - y 

                            try:
                                if y2+xdiff in indices[x2+ydiff] and y-xdiff in indices[x+ydiff]: 
                                    squares += 1
                                    print('#', x, y, x2, y2)
                            except IndexError: 
                                
                                pass

    # for i, tree1 in enumerate(indices):
    #     for tree2 in indices[i+1:]:
    #         if tree1 == tree2: continue

    #         square_len = tree2 - tree1
    #         if row + square_len >= len(data): continue

    #         bottomrow = data[row+square_len]
    #         if bottomrow[tree1] == '#' and bottomrow[tree2] == '#':
    #             squares += 1

print(squares)