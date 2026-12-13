from collections import deque
from dataclasses import dataclass
import heapq


@dataclass
class Room:
    recursive: list[list[str]]
    mundane: list[list[str]]


inp = open("input.txt").read().strip()

rooms: dict[str, Room] = {}

for r in inp.split("\n" * 3):
    room_name, recursive, mundane = r.split("\n\n")
    room_name = room_name.split('"')[1]

    rooms[room_name] = Room(
        recursive=[list(line) for line in recursive.splitlines()],
        mundane=[list(line) for line in mundane.splitlines()],
    )


def bfs_mundane(mundane: list[list[str]]):
    rows = len(mundane)
    cols = len(mundane[0])

    exits = {}
    for r in range(rows):
        for c in range(cols):
            if mundane[r][c] == ".":
                name = None
                if r == 0:
                    name = "up"
                elif c == 0:
                    name = "left"
                elif r == rows - 1:
                    name = "down"
                elif c == cols - 1:
                    name = "right"

                if name is not None:
                    exits[r, c] = name

    adjacency = {}
    for start in exits:
        adj = []
        queue = deque()
        queue.append((start, 0))
        seen = set()

        while queue:
            (r, c), dist = queue.popleft()

            if (r, c) != start and (r, c) in exits:
                # may be off by one?
                adj.append((exits[r, c], dist))

            for dr, dc in ((1, 0), (0, 1), (-1, 0), (0, -1)):
                r1, c1 = r + dr, c + dc
                if not (0 <= r1 < rows and 0 <= c1 < cols):
                    continue

                if mundane[r1][c1] == "#":
                    continue

                if (r1, c1) in seen:
                    continue

                seen.add((r1, c1))
                queue.append(((r1, c1), dist + 1))

        if adj:
            adjacency[exits[start]] = adj

    return adjacency


mundane_conns = {}

for name, r in rooms.items():
    mundane_conns[name] = bfs_mundane(r.mundane)

    print(name, mundane_conns[name])


def flip(dir: str):
    match dir:
        case "up":
            return "down"
        case "down":
            return "up"
        case "left":
            return "right"
        case "right":
            return "left"
        case _:
            assert False


def delta(dir: str):
    match dir:
        case "up":
            return (-1, 0)
        case "down":
            return (1, 0)
        case "left":
            return (0, -1)
        case "right":
            return (0, 1)
        case _:
            assert False


def dijkstra_one_level_up(
    recursive: list[list[str]],
    mundane_conns: dict[str, dict[str, list[tuple[str, int]]]],
):
    rows = len(recursive)
    cols = len(recursive[0])

    exits = set()
    for r in range(rows):
        exits.add(((r, 0), "left"))
        exits.add(((r, cols - 1), "right"))

    for c in range(cols):
        exits.add(((0, c), "up"))
        exits.add(((rows - 1, c), "down"))

    adjacency = {}
    for start in exits:
        adj = []

        queue = [(0, start)]
        explored = set()

        while queue:
            dist, node = heapq.heappop(queue)

            if node in explored:
                continue
            explored.add(node)

            if node != start and node in exits:
                adj.append((node, dist))

            neighbors = []

            (r, c), dir = node
            inner = recursive[r][c]
            for other_dir, other_dist in mundane_conns[inner].get(dir, []):
                neighbors.append((((r, c), other_dir), dist + other_dist))

            flip_dir = flip(dir)
            dr, dc = delta(flip_dir)
            r1, c1 = r + dr, c + dc
            if 0 <= r1 < rows and 0 <= c1 < cols:
                neighbors.append((((r1, c1), flip_dir), dist + 1))

            for next_node, next_dist in neighbors:
                heapq.heappush(queue, (next_dist, next_node))

        if adj:
            adjacency[start] = adj

    return adjacency


one_level_up = {}

for name, r in rooms.items():
    one_level_up[name] = dijkstra_one_level_up(r.recursive, mundane_conns)

    print(name, len(list(one_level_up[name].keys())))
