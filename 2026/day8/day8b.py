with open('input.txt', 'r') as f:
    data = f.read().splitlines()

seed = data[0].split(' ')[-1]
seedn = list(range(0, len(seed)))
p_start = int(data[1].split(' ')[-1])
p_len = int(data[2].split(' ')[-1])

full = seed
fulln = seedn
n = 0
while len(full) < p_start+p_len:
    full = full + full[n:n+n+1][::-1]
    seedn = seedn + seedn[n:n+n+1][::-1]
    n += 1
    #print(len(full)-len(seed))
    print(full)
    print(seedn)

print(full[p_start-1:p_start+p_len-1])