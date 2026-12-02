waypoints = list([l.split()[0] for l in open("input.txt")][0])

dists = [
        [6,1,2,3,4,5], #r
        [5,6,1,2,3,4], #o
        [4,5,6,1,2,3], #y
        [3,4,5,6,1,2], #g
        [2,3,4,5,6,1], #b
        [1,2,3,4,5,6], #v
        ]

res = 0

intdist = {'r': 0, 'o': 1, 'y': 2, 'g': 3, 'b': 4, 'v': 5}
def toint(w):
    return intdist[w]

current = 'r'
for w in waypoints:
    res += dists[toint(current)][toint(w)]
    current = w

print(res)
