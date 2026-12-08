
from collections import deque

with open('input.txt', 'r') as f:
    connections = f.read().splitlines()

graph = {}
for line in connections:
    origin, ends = line.split('-')
    ends = ends.split(',')

    if origin in graph:
        graph[origin].update(ends)
    else:
        graph[origin] = set(ends)

    for n in ends:
        if n in graph:
            graph[n].add(origin)
        else:
            graph[n] = {origin}

KNOWN_IDS = ['1', '2', '3']
KNOWN_COORDS = [(47, 30), (29, 59), (56, 35)]

OBJ = '2026'

# Cache BFS distances from each anchor to every node
distance_cache = {}

def getdistances(source):
    if source in distance_cache:
        return distance_cache[source]

    distances = {source: 0}
    queue = deque([source])

    while queue:
        node = queue.popleft()

        for neighbour in graph[node]:
            if neighbour not in distances:
                distances[neighbour] = distances[node] + 1
                queue.append(neighbour)

    distance_cache[source] = distances
    return distances


def getdist(a, b):
    return getdistances(a)[b]


while True:
    # Calculate target coordinates
    distances = [getdist(OBJ, i) for i in KNOWN_IDS]

    Umin, Umax = -99999, 99999
    Vmin, Vmax = -99999, 99999

    for i, (x, y) in enumerate(KNOWN_COORDS):
        d = distances[i]

        Umax = min(Umax, x + y + d)
        Umin = max(Umin, x + y - d)
        Vmax = min(Vmax, x - y + d)
        Vmin = max(Vmin, x - y - d)

    candidates = [
    (u, v)
    for u in range(Umin, Umax + 1)
    for v in range(Vmin, Vmax + 1)
    if (u - v) % 2 == 0
    and all(
        max(abs(u - (x + y)), abs(v - (x - y))) == d
        for (x, y), d in zip(KNOWN_COORDS, distances)
    )
    ]

    if len(candidates) == 1:
        u, v = candidates[0]
        print("WE DID IT")
        print(((u + v) // 2, (u - v) // 2))
        break

    # Find another uniquely determined anchor
    found = False

    for node in graph:
        if node in KNOWN_IDS: continue

        distances = [getdist(node, i) for i in KNOWN_IDS]

        Umin, Umax = -99999, 99999
        Vmin, Vmax = -99999, 99999

        for i, (x, y) in enumerate(KNOWN_COORDS):
            d = distances[i]

            Umax = min(Umax, x + y + d)
            Umin = max(Umin, x + y - d)
            Vmax = min(Vmax, x - y + d)
            Vmin = max(Vmin, x - y - d)

        candidates = [
        (u, v)
        for u in range(Umin, Umax + 1)
        for v in range(Vmin, Vmax + 1)
        if (u - v) % 2 == 0
        and all(
            max(abs(u - (x + y)), abs(v - (x - y))) == d
            for (x, y), d in zip(KNOWN_COORDS, distances)
        )
        ]

        if len(candidates) == 1:
            u, v = candidates[0]
            x = (u + v) // 2
            y = (u - v) // 2

            print("ANCHOR FOUND:", node, (x, y), getdist(node, '2026'))

            KNOWN_IDS.append(node)
            KNOWN_COORDS.append((x, y))
            found = True
            break

    if not found:
        print("No further unique anchors found!")
        if not found:
            print("No further unique anchors found!")
            print("Remaining possible coordinates:")

            distances = [getdist(OBJ, i) for i in KNOWN_IDS]

            Umin, Umax = -99999, 99999
            Vmin, Vmax = -99999, 99999

            for i, (x, y) in enumerate(KNOWN_COORDS):
                d = distances[i]

                Umax = min(Umax, x + y + d)
                Umin = max(Umin, x + y - d)
                Vmax = min(Vmax, x - y + d)
                Vmin = max(Vmin, x - y - d)

            candidates = [
                ((u + v) // 2, (u - v) // 2)
                for u in range(Umin, Umax + 1)
                for v in range(Vmin, Vmax + 1)
                if (u - v) % 2 == 0
            ]

            for coord in candidates:
                print(coord)

            break
