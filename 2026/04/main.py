# read input
with open("in.txt") as f:
    raw_lines = f.readlines()
lines = [l.strip() for l in raw_lines]

# part 1
def process_barcode(bc):
    l = len(bc)
    for n in range(1, l):
        positions = {}
        ok = True
        for i, c in enumerate(bc):
            if c == '?':
                continue
            mod = i % n
            if mod not in positions:
                positions[mod] = c
            elif positions[mod] != c:
                ok = False
                break
        if ok:
            return n
    return l


instructions = 0
for barcode in lines:
    instructions += process_barcode(barcode)
print(instructions)
# part 2
bigboi = "".join(lines)
print(process_barcode(bigboi))
