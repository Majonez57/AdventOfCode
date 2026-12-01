

with open('input.txt', 'r') as f:
    data = f.read().splitlines()

counts = {}

for number in data:
    if number in counts: counts[number] += 1
    else: counts[number] = 1

sorted = [int(k) for k,_ in sorted(counts.items(), key=lambda item: item[1], reverse=True)]

print(sorted)

print(sorted[0] * sorted[1] * sorted[2])