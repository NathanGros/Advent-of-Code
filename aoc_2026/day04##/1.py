lines = [l.split()[0] for l in open("input.txt")]

def is_matching_and_update_seq(seq, seq_size, index):
    for i in range(seq_size):
        if(index+i) >= len(line):
            continue
        if line[index+i] == "?":
            continue
        c = line[index+i]
        if seq[i] != c and seq[i] != "?":
            return ([], False)
        seq[i] = c
    return (seq, True)

def is_seq_size_valid(line, seq_size):
    seq = list("?" * seq_size)
    index = 0
    while index < len(line):
        (new_seq, matching) = is_matching_and_update_seq(seq, seq_size, index)
        if not matching:
            return False
        index += seq_size
        seq = new_seq
    return True

def get_smallest_seq(line):
    for seq_size in range(1, len(line)+1):
        if is_seq_size_valid(line, seq_size):
            return seq_size
    return len(line)


res = 0
for line in lines:
    res += get_smallest_seq(line)

print(res)
