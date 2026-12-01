--  Solution to Advent of Code 2026, Day 1
------------------------------------------
--  Dusty Shed
--
--  https://adventofcode.com/2026/day/1
--  Copy of questions in: aoc_2026_01_questions.txt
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

procedure AoC_2026_01 is

  use AoC_Toolbox, HAT;

  --  input_name : constant VString := +"mini";
  input_name : constant VString := +"aoc_2026_01";

  freq : array (1 .. 1000) of Natural := (others => 0);

  r : array (Part_Type) of VString;

  procedure Read_Data is
    i : Integer;
    f : File_Type;
  begin
    Open (f, input_name & ".txt");
    while not End_Of_File (f) loop
      Get (f, i);
      freq (i) := freq (i) + 1;
    end loop;
    Close (f);
  end Read_Data;

  procedure Do_Part_1 is
    m1, m2, m3, i1, i2, i3 : Natural := 0;
  begin
    --  Identify the three most common IDs in the list.
    for i in freq'Range loop
      if freq (i) > m1 then
        m3 := m2;
        m2 := m1;
        m1 := freq (i);
        i3 := i2;
        i2 := i1;
        i1 := i;
      elsif freq (i) > m2 then
        m3 := m2;
        m2 := freq (i);
        i3 := i2;
        i2 := i;
      elsif freq (i) > m3 then
        m3 := freq (i);
        i3 := i;
      end if;
    end loop;
    r (part_1) := +"" & i1 * i2 * i3;
  end Do_Part_1;

  procedure Do_Part_2 is
    m1, m2, m3 : Natural := freq'Last;
    i1, i2, i3 : Natural := 0;
  begin
    --  Identify the three least common IDs in the list.
    for i in freq'Range loop
      if freq (i) > 0 then
        if freq (i) < m1 then
          m3 := m2;
          m2 := m1;
          m1 := freq (i);
          i3 := i2;
          i2 := i1;
          i1 := i;
        elsif freq (i) < m2 then
          m3 := m2;
          m2 := freq (i);
          i3 := i2;
          i2 := i;
        elsif freq (i) < m3 then
          m3 := freq (i);
          i3 := i;
        end if;
      end if;
    end loop;
    r (part_2) := +"" & i1 * i2 * i3;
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
    --  Part 1: validated by AoC: 261880080.
    --  Part 2: validated by AoC: 80366627.
  end if;
end AoC_2026_01;
