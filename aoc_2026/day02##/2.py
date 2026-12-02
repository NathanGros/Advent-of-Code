waypoints = list([l.split()[0] for l in open("input.txt")][0])

bests = [
        ['r','v','b','g','y','o'], #r
        ['o','r','v','b','g','y'], #o
        ['y','o','r','v','b','g'], #y
        ['g','y','o','r','v','b'], #g
        ['b','g','y','o','r','v'], #b
        ['v','b','g','y','o','r'], #v
        ]

intdist = {'r': 0, 'o': 1, 'y': 2, 'g': 3, 'b': 4, 'v': 5}
def toint(w):
    return intdist[w]

counts = {}
for w in waypoints:
    if w not in counts:
        counts[w] = 0
    counts[w] += 1

res = 0
current = 'r'

for i in range(len(waypoints)):
    found = False
    bestlist = bests[toint(current)]
    for j in range(len(bestlist)):
        b = bestlist[j]
        if b in counts and counts[b] > 0:
            current = b
            counts[b] -= 1
            res += 6-j
            break

print(res)
