lines = [l.split() for l in open("input.txt")]

modes = ["at", "from", "between", "mirror"]

# relations[place] = [mode, x, y, place2, place3]
relations = {}
for line in lines:
    if line[2] == "at":
        coords = line[3].split(",")
        if line[0] not in relations:
            relations[line[0]] = []
        relations[line[0]].append([0, int(coords[0]), int(coords[1]), "", ""])
        continue
    elif line[2] == "between":
        if line[0] not in relations:
            relations[line[0]] = []
        relations[line[0]].append([2, 0, 0, line[3], line[5]])

        if line[3] not in relations:
            relations[line[3]] = []
        relations[line[3]].append([3, 0, 0, line[5], line[0]])

        if line[5] not in relations:
            relations[line[5]] = []
        relations[line[5]].append([3, 0, 0, line[3], line[0]])
        continue
    else:
        if line[0] not in relations:
            relations[line[0]] = []
        coords = line[2].split(",")
        relations[line[0]].append([1, int(coords[0]), int(coords[1]), line[4], ""])

        if line[4] not in relations:
            relations[line[4]] = []
        relations[line[4]].append([1, -1 * int(coords[0]), -1 * int(coords[1]), line[0], ""])
print(relations)

# coordinates[place] = [x, y]
coordinates = {}
for place in relations.keys():
    coordinates[place] = []

searching = []

def find_coords_aux(place):
    searching.append(place)
    coords = find_coords(place)
    searching.remove(place)
    return coords

def find_coords(place):
    print("place:", place)
    print("searching:", searching)
    if coordinates[place] != []:
        return coordinates[place]
    relation_list = relations[place]
    for relation in relation_list:
        print("place:", place, ", relation:", relation)
        if relation[0] == 0:
            coordinates[place] = [relation[1], relation[2]]
            return coordinates[place]
        if relation[0] == 1:
            if (relation[3]) in searching:
                continue
            other_coords = find_coords_aux(relation[3])
            if other_coords == []:
                continue
            coordinates[place] = [other_coords[0]+relation[1], other_coords[1]+relation[2]]
            return coordinates[place]
        if relation[0] == 2:
            if (relation[3]) in searching:
                continue
            if (relation[4]) in searching:
                continue
            other_coords1 = find_coords_aux(relation[3])
            if other_coords1 == []:
                continue
            other_coords2 = find_coords_aux(relation[4])
            if other_coords2 == []:
                continue
            coordinates[place] = [int((other_coords1[0]+other_coords2[0]) / 2), int((other_coords1[1]+other_coords2[1]) / 2)]
            return coordinates[place]
        if relation[0] == 3:
            if (relation[3]) in searching:
                continue
            if (relation[4]) in searching:
                continue
            other_coords1 = find_coords_aux(relation[3])
            if other_coords1 == []:
                continue
            other_coords2 = find_coords_aux(relation[4])
            if other_coords2 == []:
                continue
            coordinates[place] = [other_coords2[0]-(other_coords1[0]-other_coords2[0]), other_coords2[1]-(other_coords1[1]-other_coords2[1])]
            return coordinates[place]
    print("not found")
    return []

shovel_coords = find_coords_aux("X")
print(str(shovel_coords[0]) + "," + str(shovel_coords[1]))
