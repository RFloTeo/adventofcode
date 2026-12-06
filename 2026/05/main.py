raw_input = "[1->9] [*5] [/3] [2] [0->8] [*7] [bksp] [oct] [9]"
# raw_input = "[9] [*9] [/2] [1->9] [oct] [bksp]"
# functions
def add_digit(d):
    def f(n):
        if n == 0:
            return d
        return 10 * n + d
    return f

def mult_by(d):
    def f(n):
        return n * d
    return f

def div_by(d):
    def f(n):
        return n // d
    return f

# a and b are strings already
def find_replace(a,b):
    def f(n):
        string_in = str(n)
        list_out = []
        for c in string_in:
            if c == a:
                list_out.append(b)
            else:
                list_out.append(c)
        return int(''.join(list_out))
    return f

def to_octal(n):
    result = 0
    power = 0
    while n > 0:
        result += (n % 8) * (10 ** power)
        power += 1
        n //= 8 
    return result

def backspace(n):
    return n // 10

def no_op(n):
    return n

def comm_to_action(comm):
    stripped = comm[1:-1]
    if stripped == "oct":
        return to_octal
    if stripped == "bksp":
        return backspace
    if stripped[0] == "*":
        d = int(stripped[1:])
        return mult_by(d)
    if stripped[0] == "/":
        d = int(stripped[1:])
        return div_by(d)
    try:
        arrow = stripped.index("->")
        a = stripped[:arrow]
        b = stripped[arrow+2:]
        return find_replace(a, b)
    except ValueError:
        pass
    return add_digit(int(stripped))

# part 1
raw_comms = raw_input.split()
actions = [comm_to_action(comm) for comm in raw_comms]
actions.append(no_op)

results = set()
for a1 in actions:
    for a2 in actions:
        for a3 in actions:
            results.add(a3(a2(a1(0))))

s = 0
for n in results:
    s += n
print(s)

# part 2

actions = actions[:-1]
def find_results(q, found, actions):
    n = q.pop(0)
    for action in actions:
        new_n = action(n)
        if new_n < 10000 and new_n not in found:
            found.add(new_n)
            q.append(new_n)

res2 = {0}
to_process = [0]
while len(to_process) > 0:
    find_results(to_process, res2, actions)

s = 0
for n in res2:
    s += n
print(s)
