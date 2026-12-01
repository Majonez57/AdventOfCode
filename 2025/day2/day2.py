
def multi_rep(n):
    n_str = str(n)
    digits = len(n_str)

    for i in range(1, digits//2+1):
        if digits % i == 0: #Is divisible

            if n_str == n_str[:i] * (digits//i):
                print(n)
                return True
            else:
                pass

def multi_rep2(n):
    return any([True for i in range(1, len(str(n))//2+1) if str(n) == str(n)[:i]*(len(str(n))//i)])

print(sum([z for zs in [[n for n in y if any([True for i in range(1, len(str(n))//2+1) if str(n) == str(n)[:i]*(len(str(n))//i)])] for y in [range(int(x.split('-')[0]),int(x.split('-')[1])) for x in (open("input.txt").readline()).split(',')]] for z in zs]))

# P1
# with open("input.txt") as f:
# with open("input.txt") as f:
#     print(sum([z for zs in [[n for n in y if multi_rep2(n)] for y in [range(int(x.split('-')[0]),int(x.split('-')[1])) for x in (f.readline()).split(',')]] for z in zs]))

#     print(sum([ z for zs in [[n for n in y if (str(n)[:len(str(n))//2] == str(n)[len(str(n))//2:])] for y in [range(int(x.split('-')[0]),int(x.split('-')[1])) for x in (f.readline()).split(',')]] for z in zs]))