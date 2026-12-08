with open('input.txt', 'r') as f:
    data = f.read().splitlines()

indices = []
squares = 0

for row in range(0, len(data)): # Row
    # Gen indices of all '#' 
    indices += [(row, i) for i in range(0, len(data[row])) if data[row][i] == '#']

col_n = len(data)
row_n = len(data[0])

for (tree_y, tree_x) in indices:
    for (tree2_y, tree2_x) in indices:

        if tree2_y < tree_y or tree2_x <= tree_x: continue # <- Man this line messed me up
        if (tree_y, tree_x) == (tree2_y, tree2_x): continue

        y_diff = tree2_y - tree_y
        x_diff = tree2_x - tree_x

        if (tree2_y+x_diff, tree2_x-y_diff) in indices and (tree_y+x_diff, tree_x-y_diff) in indices: squares += 1
        # try:
        #     if data[tree2_y+x_diff][tree2_x-y_diff] == '#' and data[tree_y+x_diff][tree_x-y_diff] == '#':
        #         squares += 1
        # except IndexError: pass
print(squares)