lines = [int(l) for l in open("input.txt")]

d = {}
for id in lines:
    if id not in d:
        d[id] = 0
    d[id] += 1

ids = list(d.items())

def sortfn(t):
    return t[1]

ids.sort(key=sortfn, reverse=False)

res = ids[0][0] * ids[1][0] * ids[2][0]

print(res)
