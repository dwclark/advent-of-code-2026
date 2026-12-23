# Advent of Code 2026

## Day 6

Some notes so I can remember what I did in the future.

Part 1: The main insight is to realize:

1. There are only four points that can be corners.
2. How those corners are oriented doesn't matter for the final answer since the center of the square will be the center no matter how the corners are oriented.
3. The main tricky part is the algorithm to connect all of the points in such a way that at any given time there is one point that can be added unambiguously. My version is to pick a corner, call it the south west corner, then move east. This builds up the square one row at a time. It's tedious to keep all of the names and identifiers straight. Implementing the algorithm was much tricker than thinking it up with graph paper. But, it's still necessary to use graph paper to visualize what is happening.

Part 2: There are eight different ways to orient a square. 4 rotations, 1 horizontal flip, 1 vertical flip, and 2 diagonal flips. Instead of trying to do the flips based on the initial (arbitrary) construction, I just generated all eight orientations by generating both orientations of each of the four corners, which gives all eight orientations. Next, the main insight is to realize that the distances between 1, 2, and 3 stay the same under all orientations and that determining the correct orientation is just a matter of making sure that the paths from 1->2, 2->3, and 1->3 are the same in the constructed square as they are in the given coordinates. That fixes the orientation. Finally, compute path between what the _actual_ coordinates are for 1 and the constructed coordinates are. Shift 2026 by the same amount and you have the answer.

## Day 7

Ugh, my least favorite day so far.

First, part 1 wasn't so bad. I solved it twice. First, I just dynamically created a bunch of lambdas to pull the data on demand and just started at shovel. I couldn't make this work for part 2, so I recoded it using the cache/pre-compute all answers approach, hoping it would make part-2 work, or a least give me some insights into a solution. Neither happened.

So I went to Reddit to look at the Day 7 page for clues. I was able to solve it with the clues, I didn't look at any of the solutions. I actually did look at one python solution, only to find out the person solved it with NumPy, so not helpful for me.

That plus one of the examples suggested converting everything into linear equations. I did check out Lisp-Stat (again) to see how easy it would be to use it. I didn't feel like converting the problems to a 2000 row matrix, especially since I didn't know if it would be square. There was always a possibility that some of the data is garbage.

One of the other clues was cryptic, but helpful. They just said that Day 7 was the equivalent of Day 10 of 2025. I went back and looked at my notes and remembered how much I hated that day. However, I did leave my future self a clue: use the [Common Lisp Linear Programming Library](https://neil-lindquist.github.io/linear-programming/) for similar problems in the future. I didn't use it last year, I was too frustrated and had translated some python crap into Lisp, which worked. However this year I was willing to give it a shot. And...it worked! On basically the first try! The translation into the DSL the library provides was super simple and the solution worked!

I still hated this day. A lot.

## Day 9

One of the longer solutions I have coded for AOC. I guess it's not surprising since it's a nest of special cases.

I spent way longer on part 2 than I should have. I was trying to optimize for a case of very deep recursions. It turns out it's not that bad if you trim for cycles as you go.

## Day 10

I had to get a hint from an [actual solution](https://github.com/PetitCoinCoin/advent-of-code/blob/main/2026/day_10.py). The main hint I ended up needing was finding an admissable and helpful function for A* to work right. It turns out that the right answer is just to compute the actual distances for every cell using the solution from part 1, then take the maximum value of the solutions for where the robots are at a given time.

However, once you end up with that, the solution really takes on a particular form. My lisp solution ends up looking a lot like the solution that I ended up studying.

## Day 11

I stuck it out and figure it out without hints or peeking at solutions. The two main keys are to realize what it means to compute the reverse and any state. This is complicated by the fact that you can't keep individual results, you have to keep ranges of results.

## Day 12

It's days like today that I seriously consider giving up Advent of Code. This was the worst kind of day, a day where you learn absolutely nothing and it takes forever. It's the torture scene from Casino Royale, the book, not the movie. Bond gets tortured and the reward he gets? Vesper Lynde kills herself.

I guessed it would be like last year, a solution that is impossible unless you realize that the problem has been crafted in such a way that if you guess correctly, you get the right answer. Last year's day 12 was solved by guessing that the packing was impossible in many instances and that whatever was leftover was correct. TBH, I still have no idea what the correct guess was on this one. I ended up cheating by running someone's python solution (see the link at the top of [the source code](src/day-12.lisp)). I was shocked it gave the correct answer, but it did work.

Now I felt a little bad cheating. So I decided to try and figure out what was going on by studying the python code. Nope, it looks like all of the work that went into detecting and isolating the trick are left out. This code is just running the trick. So I decided to translate the python code to common lisp to see if that helped me understand the code better. Nope, it helped in no way.
