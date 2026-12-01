# read input
with open("in.txt") as f:
    raw_lines = f.readlines()
lines = [l.strip() for l in raw_lines]
ids = [int(l) for l in lines]

# functions

# build frequencies out of a list of items
def build_freq(l):
    frequencies = {}
    for item in l:
        if item in frequencies:
            frequencies[item] += 1
        else:
            frequencies[item] = 1
    return frequencies

# swap i1 and i2 in a list
def swap(l, i1, i2):
    if i1 >= len(l) or i2 >= len(l):
        return

    l[i1], l[i2] = l[i2], l[i1]

# parent index of index n in a heap
def heap_parent(n):
    return (n-1) // 2

# child indices of index n in a heap
def heap_children(n):
    return [2*n + 1, 2*n + 2]

# push elem onto a minheap, using f(elem) as comparison key
def minheappush(heap, elem, f=(lambda x: x)):
    heap.append(elem)
    i = len(heap) - 1
    pi = heap_parent(i)
    while i > 0 and f(heap[i]) < f(heap[pi]):
        swap(heap, i, pi)
        i = pi
        pi = heap_parent(i)

# pop the minimum element of a minheap, using f(x) as comparison key for each
# element x in the heap
def minheappop(heap, f=(lambda x: x)):
    if len(heap) == 0:
        return None
    if len(heap) == 1:
        return heap.pop()
    
    popped = heap[0]
    heap[0] = heap.pop()
    i = 0
    while True:
        kids = heap_children(i)
        chosen = kids[0]
        if chosen >= len(heap):
            break
        if kids[1] < len(heap) and f(heap[kids[1]]) < f(heap[kids[0]]):
            chosen = kids[1]
        if f(heap[i]) > f(heap[chosen]):
            swap(heap, i, chosen)
            i = chosen
        else:
            break
    return popped

# find the top k elements in an iterable using a key comparison function
def top_k(iter, k, key=(lambda x: x)):
    minh = []
    for pair in iter.items():
        minheappush(minh, pair, key)
        if len(minh) > k:
            minheappop(minh, key)
    return [pair[0] for pair in minh]

# part 1
freqs = build_freq(ids)
top_3 = top_k(freqs, 3, lambda pair: pair[1])
print ("part 1:", top_3[0] * top_3[1] * top_3[2])

# part 2
bot_3 = top_k(freqs, 3, lambda pair: -pair[1])
print ("part 2:", bot_3[0] * bot_3[1] * bot_3[2])
