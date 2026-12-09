with open('input.txt', 'r') as f:
    data = f.read().splitlines()

seed = data[0].split(' ')[-1]
# seedn = list(range(0, len(seed)))
p_start = int(data[1].split(' ')[-1])
p_len = int(data[2].split(' ')[-1])

# full = seed
# fulln = seedn
# n = 0
# while len(full) < p_start+p_len:
#     full = full + full[n:n+n+1][::-1]
#     seedn = seedn + seedn[n:n+n+1][::-1]
#     n += 1
#     #print(len(full)-len(seed))
#     print(full)
#     print(seedn)

def S(n):
    print('S', n, int((-1 + (1 - (4*n*-2))**0.5) / 2))
    return int((-1 + (1 - (4*n*-2))**0.5) / 2)

def R(s, n):
    return n - (s * (s+1)) / 2

p = []
for i in range(1, 9):
    print('---',i,'---')
    n = i
    while n > 0:
        print(n,S(n),R(S(n),n))
        n = S(n) - R(S(n), n) - 1
        print(n)

    p.append(seed[int(n)])

print(p)