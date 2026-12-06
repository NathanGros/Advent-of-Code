lines = [l.split()[0] for l in open("input.txt")]

links = {}
for line in lines:
    splitted = line.split("-")
    light = int(splitted[0])
    if light not in links:
        links[light] = []
    connections = splitted[1].split(",")
    for connection in connections:
        c = int(connection)
        links[light].append(c)
        if c not in links:
            links[c] = []
        links[c].append(light)

corner = None
iter = links.items()
for k, v in iter:
    if len(v) == 2:
        corner = k
        break

def find_width(corner):
    node = corner
    previous = node
    width = 1
    while True:
        for c in links[node]:
            if previous == c:
                continue
            lenc = len(links[c])
            if lenc < 3:
                width += 1
                return width
            if lenc < 4:
                previous = node
                node = c
                width += 1
                break


width = find_width(corner)
nb_iter_to_mid = int((width - 1) / 2)

def find_matches(lists):
    matches = []
    for n in lists[0]:
        if n in lists[1]:
            matches.append(n)
    return matches

node = corner
previous = []
for i in range(nb_iter_to_mid):
    node_links = links[node]
    for prev in previous:
        node_links.remove(prev)
    previous = node_links
    temp_connections = [links[node_links[0]], links[node_links[1]]]
    matches = find_matches(temp_connections)
    matches.remove(node)
    node = matches[0]
print(node)
