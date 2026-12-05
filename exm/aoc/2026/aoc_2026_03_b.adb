--  Solution to Advent of Code 2026, Day 3, variant B (idea: JC Moyer)
--  See: https://forum.ada-lang.io/t/2026-day-3-foggy-forest/5031/2
----------------------------------------------------------------------
--  Foggy Forest.
--
--  https://adventofcode.com/2026/day/3
--  Copy of questions in: aoc_2026_03_questions.txt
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

procedure AoC_2026_03_B is

  use AoC_Toolbox, HAT;

  --  input_name : constant VString := +"mini"; n : constant := 7; n2 : constant := 49;
  input_name : constant VString := +"aoc_2026_03"; n : constant := 141; n2 : constant := 19881;

  map : array (1 .. n, 1 .. n) of Character;
  list_i, list_j : array (1 .. n2) of Positive;  --  List of trees
  top : Natural := 0;

  r : array (Part_Type) of VString;

  procedure Read_Data is
    f : File_Type;
  begin
    Open (f, input_name & ".txt");
    for i in 1 .. n loop
      for j in 1 .. n loop
        Get (f, map (i, j));
        if map (i, j) = '#' then
          top := top + 1;
          list_i (top) := i;
          list_j (top) := j;
        end if;
      end loop;
    end loop;
    Close (f);
  end Read_Data;

  procedure Do_Part (part : Part_Type) is
    s : Natural := 0;
    di, dj : Integer;
    i1, j1, i2, j2, i3, j3, i4, j4 : Integer;
  begin

    --     *-=di-<T1>-----dj:=----*
    --     |                      |
    --     |                    di:=
    --     =dj                    |
    --     |                    <T2>
    --     |                      |
    --    <T4>                    |
    --     |                     =dj
    --     =di                    |
    --     |                      |
    --     *-----=dj-----<T3>-=di-*

    for t1 in 1 .. top - 1 loop
      for t2 in t1 + 1 .. top loop
        i1 := list_i (t1);
        i2 := list_i (t2);
        --  We have a pair of trees.
        if part = part_2 or else i2 = i1 then
          j1 := list_j (t1);
          j2 := list_j (t2);
          dj := j2 - j1;
          if dj > 0 then  --  Avoid double-counting (if dj <= 0, T4 becomes top-left and has been seen as a T1).
            di := i2 - i1;
            --  We construct trees 3 and 4, completing a square.
            i3 := i2 + dj;
            j3 := j2 - di;
            if i3 in 1 .. n and then j3 in 1 .. n and then map (i3, j3) = '#' then
              i4 := i3 - di;
              j4 := j3 - dj;
              if i4 in 1 .. n and then j4 in 1 .. n and then map (i4, j4) = '#' then
                s := s + 1;
              end if;
            end if;
          end if;
        end if;
      end loop;
    end loop;
    r (part) := +"" & s;
  end Do_Part;

  compiler_test_mode : constant Boolean := Argument_Count >= 1;
  T0 : constant Time := Clock;

begin
  Read_Data;
  Do_Part (part_1);
  Do_Part (part_2);
  if compiler_test_mode then
    if r (part_1) /= Argument (1) then
      Set_Exit_Status (1);  --  Compiler test failed.
    end if;
  else
    Put_Line (+"Done in: " & (Clock - T0) & " seconds");
    Put_Line (+"Part 1: " & r (part_1));
    Put_Line (+"Part 2: " & r (part_2));
    --  Part 1: validated by AoC: 264.
    --  Part 2: validated by AoC: 941.
  end if;
end AoC_2026_03_B;
