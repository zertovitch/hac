--  Solution to Advent of Code 2026, Day 2
------------------------------------------
--  Fulminating Farmland
--
--  https://adventofcode.com/2026/day/2
--  Copy of questions in: aoc_2026_02_questions.txt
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

procedure AoC_2026_02 is

  use AoC_Toolbox, HAT;

  input_name : constant VString := +"aoc_2026_02"; n : constant := 1083;

  subtype Prog_Type is String (1 .. n);
  prog : Prog_Type;

  --  r : array (Part_Type) of Integer;
  r : array (Part_Type) of VString;

  wp : array (Character) of Positive;

  procedure Read_Data is
    f : File_Type;
  begin
    Open (f, input_name & ".txt");
    Get (f, prog);
    Close (f);
    wp ('r') := 1;
    wp ('o') := 2;
    wp ('y') := 3;
    wp ('g') := 4;
    wp ('b') := 5;
    wp ('v') := 6;
  end Read_Data;

  procedure Do_Part_1 is
    total : Natural := 0;
    cr, nw : Positive;
  begin
    cr := 1;
    for i in prog'Range loop
      nw := wp (prog (i));
      if nw > cr then
        --  E.g. 2 to 3.
        total := total + nw - cr;
      else
        total := total + 6 + nw - cr;
      end if;
      cr := nw;
    end loop;
    r (part_1) := +"" & total;
  end Do_Part_1;

  procedure Do_Part_2 is
    stats : array (1 .. 6) of Natural := (others => 0);
    avail : array (1 .. 6) of Boolean := (others => False);
    w : Positive;
    total : Natural := 0;
    cr : Positive;
    to_do : Natural := 0;
    d, d_max : Natural;
    w_max : Positive;

  begin

    for i in prog'Range loop
      w := wp (prog (i));
      stats (w) := stats (w) + 1;
      avail (w) := True;
    end loop;

    for x in avail'Range loop
      if avail (x) then
        to_do := to_do + 1;
      end if;
    end loop;

    cr := 1;
    while to_do > 0 loop

      --  Find, for all available nw's, the longest jump from cr to nw.
      d_max := 0;
      for nw in avail'Range loop
        if avail (nw) then
          if nw > cr then
            --  E.g. 2 to 3.
            d := nw - cr;
          else
            d := 6 + nw - cr;
          end if;
          if d > d_max then
            d_max := d;
            w_max := nw;
          end if;
        end if;
      end loop;

      --  Do all waypoints of kind w_max at once.
      --  First, the jump is d_max, then 6, 6, 6, 6, ...
      total := total + d_max + (stats (w_max) - 1) * 6;
      avail (w_max) := False;
      to_do := to_do - 1;

      cr := w_max;
    end loop;

    r (part_2) := +"" & total;

  end Do_Part_2;

  compiler_test_mode : constant Boolean := Argument_Count >= 1;
  T0 : constant Time := Clock;

begin
  Read_Data;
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
    --  Part 1: validated by AoC: 3840.
    --  Part 2: validated by AoC: 6493.
  end if;
end AoC_2026_02;
