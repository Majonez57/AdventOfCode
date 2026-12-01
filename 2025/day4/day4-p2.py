import timeit


with open('input.txt', 'r') as f:
    grids = f.read().splitlines()

def part_two():
    grid = grids.copy()
    
    rown = len(grid)
    coln = len(grid[0])

    removed = 0
    none_left = True
    while none_left:
        value_matrix = [[0 for i in range(coln+2)] for j in range(rown+2)] # Create adjacency matrix of size (n+2, n+2) 
        #for row in grid: print(row)
        for element_c in range(1, rown+1):
            
            row = grid[element_c-1]

            for element_r in range(1, coln+1):
                item = row[element_r-1] # Current element

                if item == '.':
                    value_matrix[element_c][element_r] = 10 #Placeholder number
                if item == '@':
                    for x in range(-1,2):
                        for y in range(-1,2):
                            # All surrounding coordinates in the adjacency matrix
                            if x == y == 0: pass # But the middle!
                            else: 
                                value_matrix[element_c+y][element_r+x] += 1 #Add 1 to the surrounding indexes
        none_left = False # Flag for when no more piles can be removed

        for v_r in range(rown):
            for v_c in range(coln):
                item = value_matrix[v_c+1][v_r+1] 
                if item < 4:
                    removed +=1
                    none_left = True

                    grid[v_c] = grid[v_c][:v_r] + '.' + grid[v_c][v_r+1:] # Strings can't be modified in place...

    print(removed) 

print(timeit.timeit(part_two, number=10)/10)
#removed += sum([len([i for i in filter(lambda x: x < 4, row[1:-1])]) for row in value_matrix[1:-1]])

# for row in value_matrix: print(row)
# for row in value_matrix[1:-1]: print(row[1:-1], len([i for i in filter(lambda x: x < 4, row[1:-1])]))


#print(sum([len([i for i in filter(lambda x: x < 4, row[1:-1])]) for row in value_matrix[1:-1]]))


#1528 is too low.