'''
# is an obstruction; no traces can pass through this tile.
. is a damaged trace. A trace clearly was supposed to be here, but you can't tell what shape it needs to be.
| is a vertical trace. It connects to the tiles above and below it.
- is a horizontal trace. It connects to its left and right.
The last four types of tiles are all corner-shaped traces:
    F connects to the tile below it and the tile to the right.
    7 connects to the tile below it and the tile to the left.
    L connects to the tile above it and the tile to the right.
    J connects to the tile above it and the tile to the left.
'''

def p_board(board):
    for line in board:
        print(''.join(line))

with open('input.txt', 'r') as f:
    board = f.read().splitlines()

board = [list('#'+line+'#') for line in board]
board = ['#'*len(board[0])] + board + ['#'*len(board[0])]


traces = {'|': 2, '-': 3, 'F':5, '7': 7, 'L': 11, 'J': 13}

def trace_time(type, x, y):
    return traces[type] * (1 + (y-1) + 1000*(x-1))

change = True
total = 0

for y in range(1, len(board[0])-1):
        for x in range(1, len(board)-1):
            if board[y][x] in ['#','.']: continue
            total += trace_time(board[y][x], x, y)

while change:
    change = False

    for y in range(1, len(board[0])-1):
        for x in range(1, len(board)-1):
            
            if board[y][x] != '.': continue
            
            up = board[y-1][x]
            down = board[y+1][x]
            left = board[y][x-1]
            right = board[y][x+1]
            up = 1 if up in ['|', 'F', '7'] else 0 if up == '.' else 2 # Must connect to these directions
            down = 1 if down in ['|', 'L', 'J'] else 0 if down == '.' else 2
            left = 1 if left in ['-', 'F', 'L'] else 0 if left == '.' else 2
            right = 1 if right in ['-', 'J', '7'] else 0 if right == '.' else 2

            if left == right == 2 or up == down == 1:
                board[y][x] = '|'
                total += trace_time('|', x, y)
            elif left==right == 1 or up == down == 2:
                board[y][x] = '-'
                total += trace_time('-', x, y)
            elif up==right == 1 or left == down == 2:
                board[y][x] = 'L'
                total += trace_time('L', x, y)
            elif up==right == 2 or left == down == 1:
                board[y][x] = '7'
                total += trace_time('7', x, y)
            elif down==right == 1 or left == up == 2:
                board[y][x] = 'F'
                total += trace_time('F', x, y)
            elif down==right == 2 or up == left == 1:
                board[y][x] = 'J'
                total += trace_time('J', x, y)
            else: 
                continue
            print(change)
            change = True # Smething Matched

p_board(board)
print(total)

s = 0
for line in board:
    for x in line:
        if x == '.': s+= 1
print(s)