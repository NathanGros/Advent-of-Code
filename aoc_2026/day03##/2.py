lines = [list(l.split()[0]) for l in open("input.txt")]

res = 0

def test_square(lines, i, j, si, sj):
    leni = len(lines)
    lenj = len(lines[0])
    if i+si >= leni or j+sj >= lenj or i+sj >= leni or j-si >= lenj or i+si+sj >= leni or j+sj-si >= lenj:
        return False
    if i+si < 0 or j+sj < 0 or i+sj < 0 or j-si < 0 or i+si+sj < 0 or j+sj-si < 0:
        return False
    return lines[i+si][j+sj] == '#' and lines[i+sj][j-si] == '#' and lines[i+si+sj][j+sj-si] == '#'

for i in range(len(lines)):
    for j in range(len(lines[0])):
        if lines[i][j] == '.':
            continue
        for si in range(len(lines)-i):
            for sj in range(len(lines[0])-j):
                if sj == 0:
                    continue
                if test_square(lines, i, j, si, sj):
                    res += 1

print(res)
