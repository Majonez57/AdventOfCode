with open('input.txt', 'r') as f:
    connections = f.read().splitlines()

graph = {}
for line in connections:
    origin, ends = line.split('-')
    ends = ends.split(',')

    if origin in graph: graph[origin].update(ends)
    else: graph[origin] = set(ends)
    for n in ends:
        if n in graph: graph[n].add(origin)
        else: graph[n] = set([origin])

# The logic will be to remove the outer 'layer' until only one node remains
todelete = []
while len(graph) > 10:
    n = 0
    m = 0
    for node in graph:
        m +=1
        if len(graph[node]) < 4: 
            todelete.append(node)
            n+=1
        else: print(node, graph[node])
    print(m, n)

    for node in todelete: 
        graph.pop(node)
        for node2 in graph: 
            graph[node2].discard(node)

    todelete = []
    print(graph)