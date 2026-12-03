

with open('input.txt', 'r') as f:
    data = f.read().splitlines()[0]

pos = ['r', 'o', 'y', 'g', 'b', 'v']


curr = 'r'
distance = 0
for letter in data:
    li = pos.index(letter)
    ci = pos.index(curr)

    if li > ci: 
        distance += li - ci
    else:
        distance += (6 - ci) + li
    
    curr = letter

print(distance)