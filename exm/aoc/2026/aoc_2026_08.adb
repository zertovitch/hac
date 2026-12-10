--  Solution to Advent of Code 2026, Day 8
------------------------------------------
--  Word Pass.
--
--  https://adventofcode.com/2026/day/8
--  Copy of questions in: aoc_2026_08_questions.txt
--
--  Related links:
--    https://forum.ada-lang.io/
--    https://www.reddit.com/r/adventofcode/

--  The files aoc_toolbox.ad* are located in the upper directory: ..
--!hac_add_to_path ..
with AoC_Toolbox;

--  For building this program with a "full Ada" compiler,
--  such as GNAT, you need the explicit version of the HAT package.
--  The files hat*.ad* are located in ../../../src
--  See also the GNAT project file aoc_2026.gpr .
with HAT;

with Interfaces;

procedure AoC_2026_08 is

  use AoC_Toolbox, HAT, Interfaces;

  r : array (Part_Type) of VString;

  --  Example:
  --
  --  seed : constant String (1 .. 5) := "abcde";
  --  password_start: constant := 60;
  --  password_length: constant := 8;

  --  Input:
  --
  seed : constant String (1 .. 8) := "rhkgtncq";
  password_start : constant := 1320;
  password_length : constant := 16;

  function Dumb (start : Positive) return VString is
    s : VString := +seed;
    ext : VString;
    n : Positive := 1;
  begin
    while Length (s) < start + password_length loop
      ext := Slice (s, n, 2 * n - 1);
      for j in reverse 1 .. n loop
        s := s & Element (ext, j);
      end loop;
      n := n + 1;
    end loop;
    return Slice (s, password_start, password_start + password_length - 1);
  end Dumb;

  function Smart (start : Integer_64) return VString is

    function Get (pos : Integer_64) return Character is
      x : Real;
      n, i : Integer_64;
    begin
      if pos <= seed'Length then
        return seed (Integer (pos));
      end if;
      --  Let f(n) be the position of last letter of construction step n.
      --  Clearly, f(n) = seed'Length + 1 + 2 + 3 + ... + n = seed'Length + (n * (n + 1)) / 2.
      --  We want to find the smallest integer n such as pos <= f(n)   [1].
      --  For that, we solve x (real) such as pos = f(x).
      --  We have: pos = f(x) <= f(n).
      --  Since f is a growing function, we also have: x <= n.
      --  We also know that f(n-1) < pos: from
      --  the above assumption, we cannot have pos <= f(n-1).
      --  Hence, n-1 < x <= n.
      --
      x := -0.5 + Sqrt (0.25 + 2.0 * Real (pos - seed'Length));
      n := Integer_64 (x - 1.0);  --  Be sure we start not too high due to rounding.
      loop
        i := seed'Length + (n * (n + 1)) / 2 - pos;
        --  i = f(n) - pos, must be in 0 .. n-1.
        --  We know that when n fullfils the assuption [1], then
        --  we have i < n (since: pos > f(n-1) = f(n)-n, then n > f(n)-pos = i).
        --  So, as soon as i >= 0, [1] is fullfilled and i is also < n.
        exit when i >= 0;
        n := n + 1;
      end loop;
      return Get (n + i);  --  We know that s(pos) is a copy of s(n+i).
    end Get;

    res : String (1 .. password_length);

  begin
    for i in res'Range loop
      res (i) := Get (start + Integer_64 (i - 1));
    end loop;
    return +res;
  end Smart;

  procedure Do_Part_1 is
    var_1 : constant VString := Dumb (password_start);
    var_2 : constant VString := Smart (password_start);
  begin
    if var_1 /= var_2 then
      Put_Line ("Bug in one of the methods!");
    end if;
    r (part_1) := var_1;
  end Do_Part_1;

  procedure Do_Part_2 is
  begin
    r (part_2) := Smart (start => 100000000000000 + Integer_64 (password_start));
  end Do_Part_2;

  compiler_test_mode : constant Boolean := Argument_Count >= 1;
  T0 : constant Time := Clock;

begin
  Do_Part_1;
  Do_Part_2;
  if compiler_test_mode then
    if r (part_1) /= Argument (1) or r (part_2) /= Argument (2) then
      Set_Exit_Status (1);  --  Compiler test failed.
    end if;
  else
    Put_Line (+"Done in: " & (Clock - T0) & " seconds");
    Put_Line (+"Part 1: " & r (part_1));
    Put_Line (+"Part 2: " & r (part_2));
    --  Part 1: validated by AoC: qckhtgkcntgrrkhh.
    --  Part 2: validated by AoC: kgthkrqtncthkrqc.
  end if;
end AoC_2026_08;
