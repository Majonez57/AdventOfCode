import timeit


with open('input.txt', 'r') as f:
    grid = f.read().splitlines()

def day_1():
    value_matrix = [[0 for i in range(len(grid[0])+2)] for j in range(len(grid)+2)]

    for element_c in range(1, len(grid)+1):
        
        row = grid[element_c-1]

        for element_r in range(1, len(grid[0])+1):
            item = row[element_r-1]

            if item == '.':
                value_matrix[element_c][element_r] = 50
            if item == '@':
                for x in range(-1,2):
                    for y in range(-1,2):
                        if x == y == 0: pass 
                        else: 
                            value_matrix[element_c+y][element_r+x] += 1
        
    # for row in value_matrix: print(row)
    # for row in value_matrix[1:-1]: print(row[1:-1], len([i for i in filter(lambda x: x < 4, row[1:-1])]))


    print(sum([len([i for i in filter(lambda x: x < 4, row[1:-1])]) for row in value_matrix[1:-1]]))

print(timeit.timeit(day_1, number=100)/100)
#1528 is too low.