with open('input.txt', 'r') as f:
    points = [[int(n) for n in p.split(',')] for p in f.read().splitlines()]

#squares = [(1+abs(points[i][0]-points[j][0]))*(1+abs(1+points[i][1]-points[j][1])) for i in range(len(points)) for j in range(len(points)) if i > j]

squares = []
for i in range(len(points)):
    for j in range(len(points)):
        if i<j: #Ensure unique corners
            x1,y1 = points[i]
            x1p,y1p = points[i-1] if i > 0 else points[len(points)-1]
            x1n,y1n = points[i+1] if i < len(points)-1 else points[0]

            # Must share at least one dim with the other point
            x2,y2 = points[j]
            x2p,y2p = points[j-1] if j > 0 else points[len(points)-1]
            x2n,y2n = points[j+1] if j < len(points)-1 else points[0]
            
            new_point1 = (x1,y2)
            new_point2 = (x2,y1)
            print((x1, y1), (x2, y2), new_point1, new_point2)


            if new_point1[0] == x1p:
                if abs((y1 - new_point1[1])) > abs(y1-y1p): continue
                print("S1")
            elif new_point1[1] == y1p:
                if abs((x1 - new_point1[0])) > abs(x1-x1p): continue
                print("S2")
            elif new_point1[0] == x1n:
                if abs((y1 - new_point1[1])) > abs(y1-y1n): continue
                print("S3")
            elif new_point1[1] == y1n:
                if abs((x1 - new_point1[0])) > abs(x1-x1n): continue
                print("S4")
            
            if new_point2[0] == x1p:
                if abs((y1 - new_point2[1])) > abs(y1-y1p): continue
                print("S1")
            elif new_point2[1] == y1p:
                if abs((x1 - new_point2[0])) > abs(x1-x1p): continue
                print("S2")
            elif new_point2[0] == x1n:
                if abs((y1 - new_point2[1])) > abs(y1-y1n): continue
                print("S3")
            elif new_point2[1] == y1n:
                if abs((x1 - new_point2[0])) > abs(x1-x1n): continue
                print("S4")
            
            #squares.append([(x1,y1),(x2,y2),(1+abs(points[i][0]-points[j][0]))*(1+abs(points[i][1]-points[j][1]))])
            squares.append([(1+abs(points[i][0]-points[j][0]))*(1+abs(points[i][1]-points[j][1]))])



print(max(squares))

#print(sorted([(1+abs(points[i][0]-points[j][0]))*(1+abs(points[i][1]-points[j][1])) for i in range(len(points)) for j in range(len(points)) if i > j])[-1])
