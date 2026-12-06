def fill_axis(corner, x_axis):
    x_axis.append(corner)
    x_node = links[corner][0]
    previous = corner
    while True:
        x_axis.append(x_node)
        if len(links[x_node]) <= 2:
            break
        x_links = links[x_node]
        for x_link in x_links:
            if x_link == previous:
                continue
            if len(links[x_link]) >= 4:
                continue
            previous = x_node
            x_node = x_link
            break

def find_matches(lists):
    matches = []
    for n in lists[0]:
        if n in lists[1]:
            matches.append(n)
    return matches

def find_next(node, previous):
    node_links = links[node].copy()
    node_links.remove(previous)
    for node_link in node_links:
        matches = find_matches([links[node_link], links[previous]])
        if len(matches) == 1:
            return node_link
    return -1

def find_coordinates(x_axis, n):
    # not in grid
    if n not in links:
        return [-1, -1]
    # on axis
    for i in range(len(x_axis)):
        if x_axis[i] == n:
            return [i, 0]
    # anywhere else in the grid
    for direction in links[n]:
        node = direction
        previous = n
        nb_iter = 0
        while node != -1:
            nb_iter += 1
            new_node = find_next(node, previous)
            previous = node
            node = new_node
        for i in range(len(x_axis)):
            if x_axis[i] == previous:
                return[i, nb_iter]
    return [-1, -1]



def translate(coord, delta):
    return [coord[0] + delta[0], coord[1] + delta[1]]

def rotate(coord, origin):
    return [coord[1]-origin[1]+origin[0], -(coord[0]-origin[0])+origin[1]]

def flip(coord, origin):
    return [coord[0] - 2 * (coord[0] - origin[0]), coord[1]]

def find_new_coords(coord1, new_coord1, coord2, new_coord2, coord3, new_coord3, coord4):
    # translation
    translation_delta = [new_coord1[0] - coord1[0], new_coord1[1] - coord1[1]]
    computed_coord1 = translate(coord1, translation_delta)
    computed_coord2 = translate(coord2, translation_delta)
    computed_coord3 = translate(coord3, translation_delta)
    computed_coord4 = translate(coord4, translation_delta)
    # rotation
    for i in range(4):
        if computed_coord2 == new_coord2:
            break
        computed_coord1 = rotate(computed_coord1, new_coord1)
        computed_coord2 = rotate(computed_coord2, new_coord1)
        computed_coord3 = rotate(computed_coord3, new_coord1)
        computed_coord4 = rotate(computed_coord4, new_coord1)
    # flip
    if computed_coord2 != new_coord2 or computed_coord3 != new_coord3:
        computed_coord1 = flip(computed_coord1, new_coord1)
        computed_coord2 = flip(computed_coord2, new_coord1)
        computed_coord3 = flip(computed_coord3, new_coord1)
        computed_coord4 = flip(computed_coord4, new_coord1)
    # rotation 2
    for i in range(4):
        if computed_coord2 == new_coord2:
            return computed_coord4
            break
        computed_coord1 = rotate(computed_coord1, new_coord1)
        computed_coord2 = rotate(computed_coord2, new_coord1)
        computed_coord3 = rotate(computed_coord3, new_coord1)
        computed_coord4 = rotate(computed_coord4, new_coord1)
    return [0, 0]





# make graph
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

# find arbitrary x axis nodes
corner = None
iter = links.items()
for k, v in iter:
    if len(v) == 2:
        corner = k
        break
x_axis = []
fill_axis(corner, x_axis)

# march in the same direction until x_axis is hit, this can compute coordinates
coord_1 = find_coordinates(x_axis, 1)
coord_2 = find_coordinates(x_axis, 2)
coord_3 = find_coordinates(x_axis, 3)
coord_2026 = find_coordinates(x_axis, 2026)

# apply translation, flip, and rotations to match coordinates
res = find_new_coords(coord_1, [47, 30], coord_2, [29, 59], coord_3, [56, 35], coord_2026)
print(str(res[0]) + "," + str(res[1]))
