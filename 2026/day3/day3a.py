

with open('input.txt', 'r') as f:
    data = f.read().splitlines()

squares = 0
for row in range(0, len(data)): # Row
    # Gen indices of all '#' 
    indices = [i for i in range(0, len(data[row])) if data[row][i] == '#']

    for i, tree1 in enumerate(indices):
        for tree2 in indices[i+1:]:
            if tree1 == tree2: continue

            square_len = tree2 - tree1
            if row + square_len >= len(data): continue

            bottomrow = data[row+square_len]
            if bottomrow[tree1] == '#' and bottomrow[tree2] == '#':
                squares += 1

print(squares)