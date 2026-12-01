with open('input.txt', 'r') as f:
    points = [[int(n) for n in p.split(',')] for p in f.read().splitlines()]

#squares = [(1+abs(points[i][0]-points[j][0]))*(1+abs(1+points[i][1]-points[j][1])) for i in range(len(points)) for j in range(len(points)) if i > j]



print(sorted([(1+abs(points[i][0]-points[j][0]))*(1+abs(points[i][1]-points[j][1])) for i in range(len(points)) for j in range(len(points)) if i > j])[-1])
