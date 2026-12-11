# Advent of Code 2026

## Day 6

Some notes so I can remember what I did in the future.

Part 1: The main insight is to realize:

1. There are only four points that can be corners.
2. How those corners are oriented doesn't matter for the final answer since the center of the square will be the center no matter how the corners are oriented.
3. The main tricky part is the algorithm to connect all of the points in such a way that at any given time there is one point that can be added unambiguously. My version is to pick a corner, call it the south west corner, then move east. This builds up the square one row at a time. It's tedious to keep all of the names and identifiers straight. Implementing the algorithm was much tricker than thinking it up with graph paper. But, it's still necessary to use graph paper to visualize what is happening.

Part 2: There are eight different ways to orient a square. 4 rotations, 1 horizontal flip, 1 vertical flip, and 2 diagonal flips. Instead of trying to do the flips based on the initial (arbitrary) construction, I just generated all eight orientations by generating both orientations of each of the four corners, which gives all eight orientations. Next, the main insight is to realize that the distances between 1, 2, and 3 stay the same under all orientations and that determining the correct orientation is just a matter of making sure that the paths from 1->2, 2->3, and 1->3 are the same in the constructed square as they are in the given coordinates. That fixes the orientation. Finally, compute path between what the _actual_ coordinates are for 1 and the constructed coordinates are. Shift 2026 by the same amount and you have the answer.
