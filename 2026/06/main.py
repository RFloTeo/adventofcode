import math
# read input
with open("in.txt") as f:
    raw_lines = f.readlines()
lines = [l.strip() for l in raw_lines]
from_processed = [l.split('-') for l in lines]
adj_dict = {int(l[0]): [int(s) for s in l[1].split(',')] for l in from_processed}

# part 1
vals = set()
for frm, tos in adj_dict.items():
    vals.add(frm)
    for to in tos:
        vals.add(to)
for frm in vals:
    if frm not in adj_dict:
        adj_dict[frm] = []
        continue
    tos = adj_dict[frm]
    for to in tos:
        if to not in adj_dict:
            adj_dict[to] = [frm]
        elif frm not in adj_dict[to]:
            adj_dict[to].append(frm)

# find a corner
corner = 0
for val in vals:
    if len(adj_dict[val]) == 2:
        corner = val
        break
diagonal = [corner]

# traverse diagonal
# mids are 2 points adjacent to 2 consecutive diagonal points
prev_step = corner
mids = adj_dict[corner]
while len(mids) == 2:
    # find next diagonal point, adjacent to mids and not prev_step
    current = 0
    for point, adj in adj_dict.items():
        if point != prev_step and mids[0] in adj and mids[1] in adj:
            current = point
            # next mids are adj - mids
            mids = [n for n in adj if n not in mids]
            break
    diagonal.append(current)
    prev_step = current
    if current == 0:
        raise Exception("something's up")
midpoint = (len(diagonal) - 1) // 2
print(diagonal[midpoint])

# part 2
# these were hand adjusted based on outputs
origin = (20,26)
dim1_rev = 1 # set to -1 to reverse
dim2_rev = 1 # set to -1 to reverse
flipped = False # set to True to flip the dimensions

#build the grid
grid = []

# first row
prev_step = corner
prev_prev = 0
first_row = [corner]
target_corners = [n for n in adj_dict if len(adj_dict[n]) == 2 and n not in diagonal]
while prev_step not in target_corners:
    # find the next step: target corner or 3 connections(edge point), adj to prev, not prev prev
    current = 0
    for candidate in adj_dict[prev_step]:
        if candidate != prev_prev and (len(adj_dict[candidate]) == 3 or candidate in target_corners):
            current = candidate
            break
    first_row.append(current)
    prev_prev = prev_step
    prev_step = current
grid.append(first_row)
rows = 1
cols = len(first_row)

# build rows from previous ones
last_row = False
while not last_row:
    # find first element of this row, adjacent to the first in the prev row and not on the prev row or the row before that
    prev_row_starter = grid[-1][0]
    starter = [n for n in adj_dict[prev_row_starter] if n != grid[-1][1] and (rows == 1 or n!= grid[-2][0])][0]
    if starter in target_corners:
        last_row = True
    row = [starter]
    for i in range(1, cols):
        # find element adjacent to the previous one and the one above
        next_elem = [n for n in adj_dict[grid[-1][i]] if n in adj_dict[row[i-1]] and n != grid[-1][i-1]][0]
        row.append(next_elem)
    grid.append(row)
    rows += 1

interesting = [1,2,3,2026]
coords = {}
for i in range(rows):
    for j in range(cols):
        key = grid[i][j]
        if key in interesting:
            x = i
            y = j
            if flipped:
                x, y = y,x
            x *= dim1_rev
            y *= dim2_rev
            x += origin[0]
            y += origin[1]
            coords[key] = (x,y)
print(coords)
