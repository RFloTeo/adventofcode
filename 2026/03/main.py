import utils
# read input
with open("in.txt") as f:
    raw_lines = f.readlines()
lines = [l.strip() for l in raw_lines]

# part 1
diff_classes = {}
# x counts up to down, y counts left to right
# 2 trees make a diagonal if their x - y is the same
for x in range(len(lines)):
    for y in range(len(lines[0])):
        if lines[x][y] == '.':
            continue # not a tree
        diff = x - y
        if diff not in diff_classes:
            diff_classes[diff] = []
        diff_classes[diff].append((x,y))

squares = 0
for diff, clss in diff_classes.items():
    l = len(clss)
    for i1 in range(l):
        for i2 in range(i1+1, l):
            x1, y1 = clss[i1]
            x2, y2 = clss[i2]
            if lines[x1][y2] == '#' and lines[x2][y1] == '#':
                squares += 1
print("Part 1:", squares)
# part 2
trees = []
rows = len(lines)
cols = len(lines[0])
for i in range(rows):
    for j in range(cols):
        if lines[i][j] == '#':
            trees.append((i, j))

def is_tree(x, y):
    return x >= 0 and x < rows and y >= 0 and y < cols and lines[x][y] == '#'

rotated_squares = 0
for i, (x1, y1) in enumerate(trees):
    for x2, y2 in trees[(i+1):]:
         a = x2 - x1
         b = y2 - y1
         if is_tree(x1+a+b, y1+b-a) and is_tree(x1+b, y1-a):
             rotated_squares += 1 

print("Part 2:", rotated_squares)
print("part 2 i think actually:", rotated_squares // 2)
