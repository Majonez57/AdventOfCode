

with open('input.txt', 'r') as f:
    data = f.read().splitlines()[0]

#data = 'roygbvroygbvroygbv'

pos = ['r', 'o', 'y', 'g', 'b', 'v']

fpos = ['r','v','b','g','y','o']


data_sorted = sorted(data, key=lambda x: fpos.index(x))

print(data_sorted)

curr = 'r'
distance = 0
for letter in data_sorted:
    li = pos.index(letter)
    ci = pos.index(curr)

    if li > ci: 
        distance += li - ci
    else:
        distance += (6 - ci) + li
    
    curr = letter

print(distance)