buttons = [l.split() for l in open("input.txt")][0]

# enum
button_types = ["append", "mult", "div", "replace", "oct", "bksp"]

def get_btn(button_str):
    raw_btn = button_str[1:-1]
    if raw_btn == "bksp":
        return (5, 0, 0)
    if raw_btn == "oct":
        return (4, 0, 0)
    if raw_btn[0] == "*":
        return (1, int(raw_btn[1:]), 0)
    if raw_btn[0] == "/":
        return (2, int(raw_btn[1:]), 0)
    if "->" in raw_btn:
        splitted = raw_btn.split("->")
        return (3, int(splitted[0]), int(splitted[1]))
    return (0, int(raw_btn), 0)

def apply_append(val, val1):
    if val == "0":
        return str(val1)
    return val + str(val1)

def apply_mult(val, val1):
    return str(int(val) * val1)

def apply_div(val, val1):
    return str(int(int(val) / val1))

def apply_replace(val, val1, val2):
    return val.replace(str(val1), str(val2))

def apply_oct(val):
    return str(oct(int(val)))[2:]

def apply_bksp(val):
    if len(val) <= 1:
        return "0"
    return val[:-1]

def apply_operation(val, btn_type, val1, val2):
    match btn_type:
        case 0:
            return apply_append(val, val1)
        case 1:
            return apply_mult(val, val1)
        case 2:
            return apply_div(val, val1)
        case 3:
            return apply_replace(val, val1, val2)
        case 4:
            return apply_oct(val)
        case 5:
            return apply_bksp(val)
    return val

btn_list = []
for button in buttons:
    btn_list.append(get_btn(button))

vals_str = ["0"]
for i in range(3):
    new_vals_str = []
    for btn in btn_list:
        for val in vals_str:
            new_vals_str.append(apply_operation(val, btn[0], btn[1], btn[2]))
    vals_str = list(set(vals_str + new_vals_str))
vals = list(map(int, vals_str))

res = sum(vals)
print(res)
