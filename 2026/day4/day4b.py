with open('input.txt', 'r') as f:
    codes = f.read().splitlines()

count = 0

def same(seq1, seq2):
    zipped = zip(seq1, seq2[:len(seq1)])
    return [a == b or a == '?' for (a, b) in zipped].all()
    
def combine_or_fail(part1, part2):
    zipped = zip(part1, part2)

    combined = ''
    for (a,b) in zipped:
        if a == b: combined += a
        elif a == '?': combined += b
        elif b == '?': combined += a
        else:
            return False
    
    #print('C', part1, part2, combined)
    return combined

codes = [''.join(codes)]

count = 0
for code in codes:
    unc = code.count('?')
    if unc >= len(code)-1: 
        count += 1
        continue

    code_len = len(code)
    for partition_len in range(1, code_len):
        
        code_w = code + ('?' * (partition_len - (code_len % partition_len)))
        code_parts = [code_w[i:i+partition_len] for i in range(0, code_len,partition_len)]

        combined = code_parts[0]
        #print(code_parts)
        for i in range(1, len(code_parts)):
            #print('CHECKING:', combined, code_parts[i])
            combined = combine_or_fail(combined, code_parts[i])

            if combined == False: 
                #print('PARTITION FAILED: ', combined)
                break # this partion fails

        else: # Partition is successful

            print(code, '->', combined, ':', partition_len)
            print('---')

            count += partition_len
            break

    else:
        count += len(code) # no possible partition

print(count)