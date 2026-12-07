# /// script
# dependencies = [
#     "z3-solver"
# ]
# ///

# I should come back and implement like, proper Gaussian Elimination for this
# problem, but right now my brain is too tired, just throw it into z3

import re

from z3 import *

with open("input.txt") as f:
    input = f.read().strip()

s = Solver()

vars = {}


def make_vars(n):
    if n not in vars:
        vars[n] = (Real(f"{n}_x"), Real(f"{n}_y"))
    return vars[n]


for line in input.splitlines():
    if model := re.fullmatch(r"([A-Z]+) is at (\d+),(\d+)", line):
        a, x, y = model.groups()
        x, y = int(x), int(y)
        a_x, a_y = make_vars(a)
        s.add(a_x == x, a_y == y)
    elif model := re.fullmatch(r"([A-Z]+) is ([+-]\d+),([+-]\d+) from ([A-Z]+)", line):
        a, x, y, b = model.groups()
        x, y = int(x), int(y)
        a_x, a_y = make_vars(a)
        b_x, b_y = make_vars(b)
        s.add(a_x == b_x + x, a_y == b_y + y)
    elif model := re.fullmatch(r"([A-Z]+) is between ([A-Z]+) and ([A-Z]+)", line):
        a, b, c = model.groups()
        a_x, a_y = make_vars(a)
        b_x, b_y = make_vars(b)
        c_x, c_y = make_vars(c)
        s.add(a_x == (b_x + c_x) / 2, a_y == (b_y + c_y) / 2)

assert s.check() == sat


def print_var(n, model):
    x, y = vars[n]
    print(f"{model[x]},{model[y]}")


model = s.model()
print_var("SHOVEL", model)
print_var("X", model)
