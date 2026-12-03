lines = [list(l.split()[0]) for l in open("input.txt")]

res = 0

for i in range(len(lines)):
    for j in range(len(lines[0])):
        if lines[i][j] == '.':
            continue
        k = 1
        while i+k < len(lines) and j+k < len(lines[0]):
            if lines[i+k][j] == '#' and lines[i][j+k] == '#' and lines[i+k][j+k] == '#':
                res += 1
            k += 1

print(res)
