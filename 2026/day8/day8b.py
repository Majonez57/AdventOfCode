with open('input.txt', 'r') as f:
    data = f.read().splitlines()

seed = data[0].split(' ')[-1]
# seedn = list(range(0, len(seed)))
p_start = int(data[1].split(' ')[-1])
p_len = int(data[2].split(' ')[-1])

def find_step_and_toe(n):
    S = int((-1 + (1 - (4*n*-2))**0.5) / 2) + 1
    T = int(((S * (S+1)) / 2) - n)
    return S, T

def find_value_at(n):
    if n < len(seedn):
        return seedn[n]
    else:
        step, toe = find_step_and_toe(n - len(seed))
        value = step + toe - 2 
        return find_value_at(value)

p_start += 100000000000000
print(''.join([seed[find_value_at(p_start+i-1)] for i in range(0, p_len)]))
