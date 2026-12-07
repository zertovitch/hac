--- Day 7: Lava Flows ---

The Elves bring the train to a stop at the base of a large volcano. An entire barrel of quantum uncertainty has been buried here under the ash and volcanic rock for security reasons.

For additional security reasons (and definitely not just because the Elf responsible for bringing the shovel forgot to bring the shovel), the Elves didn't bring the shovel.

Fortunately, there is an emergency backup shovel nearby, which can be found by following the very convenient emergency backup shovel location instructions (your puzzle input) that one of the Elves keeps taped to the inside of his hat at all times.

The location instructions describe a set of 2D locations, each named by a unique sequence of capital letters. The locations are described in the following ways:

    X is at 123,456 means that location X is at coordinates 123,456.
    Y is -2,+8 from X means that location Y's coordinates can be found by starting at location X and then going -2,+8 from there. (So, if X were at 123,456, then Y would be at 121,464.)
    Z is between X and Y means that location Z is exactly halfway between locations X and Y. (So, if X were at 123,456 and Y were at 121,464, then Z would be at 122,460.)

For example:

A is at 10606,13707
B is +17,-161 from A
C is -91,+60 from D
E is at 10379,13888
G is +0,-0 from H
SHOVEL is between F and C
F is at 9960,13817
D is between E and B

You can find the SHOVEL by following the instructions as necessary:

    SHOVEL is between F and C. F is at 9960,13817, but C is unknown.
    C is -91,+60 from D, but the location of D is unknown.
    D is between E (at 10379,13888) and B (unknown).
    B is +17,-161 from A (which is at 10606,13707). So, B must be at 10623,13546.
    Now that B and E are known, D must be exactly halfway between them at 10501,13717.
    That means C must be at 10410,13777 (-91,+60 from D).
    Since SHOVEL is exactly halfway between F (9960,13817) and C, SHOVEL must be at 10185,13797.

So, in this example, the SHOVEL is at 10185,13797.

As he hands you the document from the inside of his hat, the Elf warns you to be careful; there are a lot of extra unrelated instructions in there for non-shovel things. What are the coordinates of the SHOVEL?

--- Part Two ---

The Elves excitedly locate the shovel under a pile of excellent metamorphic rocks! Unfortunately, there's another problem.

As an even further layer of security, the Elves also don't actually know where the barrel of quantum uncertainty was buried.

Fortunately, the Elf who gave you the instructions remembers one important detail: they buried it under a giant X.

Check your location instructions again. What are the coordinates of the X?
