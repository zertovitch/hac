--  Solution to Advent of Code 2026, Day 5
------------------------------------------
--  Rhythmic Factory
--
--  https://adventofcode.com/2026/day/5
--  Copy of questions in: aoc_2026_05_questions.txt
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

procedure AoC_2026_05 is

  use AoC_Toolbox, HAT, Interfaces;

  r : array (Part_Type) of Integer_64;

  function X_to_Nine (number, x : Natural) return Natural is
    res : Natural := 0;
    n : Natural := number;
    d : Natural;
    m : Positive := 1;
  begin
    if x = 0 and then number = 0 then
      return 9;
    end if;
    while n > 0 loop
      d := n mod 10;
      n := n / 10;
      if d = x then
        d := 9;
      end if;
      res := res + m * d;
      m := m * 10;
    end loop;
    return res;
  end X_to_Nine;

  function Octal_as_Decimal (number : Natural) return Natural is
    res : Natural := 0;
    n : Natural := number;
    d : Natural;
    m : Positive := 1;
  begin
    while n > 0 loop
      d := n mod 8;
      n := n / 8;
      res := res + m * d;
      m := m * 10;
    end loop;
    return res;
  end Octal_as_Decimal;

  is_example : constant Boolean := False;

  procedure Do_Part (part : Part_Type) is

    max_num : constant := 9999;

    number_seen   : array (0 .. max_num) of Boolean;
    extra_buttons : array (0 .. max_num) of Natural;

    procedure Try (current : Natural; buttons : Natural) is
    begin

      if current > max_num then
        return;
      end if;

      number_seen (current) := True;

      if buttons = 0 then
        return;
      end if;

      if extra_buttons (current) >= buttons then
        --  Already explored
        return;
      end if;

      if is_example then
        --  Example: [9] [*9] [/2] [1->9] [oct] [bksp]
        Try (current * 10 + 9,           buttons - 1);
        Try (current * 9,                buttons - 1);
        Try (current / 2,                buttons - 1);
        Try (X_to_Nine (current, 1),     buttons - 1);
        Try (Octal_as_Decimal (current), buttons - 1);
        Try (current / 10,               buttons - 1);
      else
        --  Input: [0->9] [5] [1->9] [oct] [*7] [bksp] [7] [*9] [/3]
        Try (X_to_Nine (current, 0),     buttons - 1);
        Try (current * 10 + 5,           buttons - 1);
        Try (X_to_Nine (current, 1),     buttons - 1);
        Try (Octal_as_Decimal (current), buttons - 1);
        Try (current * 7,                buttons - 1);
        Try (current / 10,               buttons - 1);
        Try (current * 10 + 7,           buttons - 1);
        Try (current * 9,                buttons - 1);
        Try (current / 3,                buttons - 1);
      end if;

      extra_buttons (current) := buttons;

    end Try;

    sum : Integer_64 := 0;

  begin
    --  !! HAC known issue: aggregate (others => ...) creates 10000 instructions...
    for i in 0 .. max_num loop
      number_seen (i) := False;
      extra_buttons (i) := 0;
    end loop;

    case part is
      when part_1 => Try (0, 3);
      when part_2 => Try (0, 15);
    end case;

    for i in number_seen'Range loop
      if number_seen (i) then
        sum := sum + Integer_64 (i);
      end if;
    end loop;

    r (part) := sum;

  end Do_Part;

  compiler_test_mode : constant Boolean := Argument_Count >= 1;
  T0 : constant Time := Clock;

begin
  Do_Part (part_1);
  Do_Part (part_2);
  if compiler_test_mode then
    if +r (part_1)'Image /= ' ' & Argument (1) or
       +r (part_2)'Image /= ' ' & Argument (2)
    then
      Set_Exit_Status (1);  --  Compiler test failed.
    end if;
  else
    Put_Line (+"Done in: " & (Clock - T0) & " seconds");
    Put_Line (+"Part 1:" & r (part_1)'Image);
    Put_Line (+"Part 2:" & r (part_2)'Image);
    --  Part 1: validated by AoC: 26802.
    --  Part 2: validated by AoC: 38501760.
  end if;
end AoC_2026_05;
