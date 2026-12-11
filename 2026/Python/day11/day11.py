import os

with open(os.path.expanduser("~/.aoc/2026/day11.txt")) as f:
    input = f.read()
    acc = 2026

    for line in input.split("\n"):
        if "if" in line:
            line += " else acc"
        exec(line)
    print(acc)
