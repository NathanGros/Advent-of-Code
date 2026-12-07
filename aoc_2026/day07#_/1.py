lines = [l.split() for l in open("input.txt")]

modes = ["at", "from", "between"]

# relations[place] = [mode, x, y, place2, place3]
relations = {}
for line in lines:
    if line[2] == "at":
        coords = line[3].split(",")
        relations[line[0]] = [0, int(coords[0]), int(coords[1]), "", ""]
        continue
    elif line[2] == "between":
        relations[line[0]] = [2, 0, 0, line[3], line[5]]
        continue
    else:
        coords = line[2].split(",")
        relations[line[0]] = [1, int(coords[0]), int(coords[1]), line[4], ""]

# coordinates[place] = [x, y]
coordinates = {}
for place in relations.keys():
    coordinates[place] = []

def find_coords(place):
    if coordinates[place] != []:
        return coordinates[place]
    relation = relations[place]
    if relation[0] == 0:
        coordinates[place] = [relation[1], relation[2]]
        return coordinates[place]
    if relation[0] == 1:
        other_coords = find_coords(relation[3])
        coordinates[place] = [other_coords[0]+relation[1], other_coords[1]+relation[2]]
        return coordinates[place]
    if relation[0] == 2:
        other_coords1 = find_coords(relation[3])
        other_coords2 = find_coords(relation[4])
        coordinates[place] = [int((other_coords1[0]+other_coords2[0]) / 2), int((other_coords1[1]+other_coords2[1]) / 2)]
        return coordinates[place]
    return []

shovel_coords = find_coords("SHOVEL")
print(str(shovel_coords[0]) + "," + str(shovel_coords[1]))
