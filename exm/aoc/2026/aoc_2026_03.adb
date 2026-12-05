--  Solution to Advent of Code 2026, Day 3
------------------------------------------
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

procedure AoC_2026_03 is

  use AoC_Toolbox, HAT;

  input_name : constant VString := +"aoc_2026_03"; n : constant := 141;

  map : array (1 .. n, 1 .. n) of Character;

  r : array (Part_Type) of VString;

  procedure Read_Data is
    f : File_Type;
  begin
    Open (f, input_name & ".txt");
    for i in 1 .. n loop
      for j in 1 .. n loop
        Get (f, map (i, j));
      end loop;
    end loop;
    Close (f);
  end Read_Data;

  verbosity : constant Natural := 0;

  procedure Do_Part (part : Part_Type) is
    s : Natural := 0;
    i2, j2, i4, j4, i3, j3 : Integer;
    rot_max : Natural;
    display : array (1 .. n, 1 .. n) of Character;
  begin

    case part is
      when part_1 => rot_max := 0;
      when part_2 => rot_max := n - 1;
    end case;

    --  Unrotated:
    --
    --    p1--p2
    --    |    |
    --    |    |
    --    p4--p3
    --
    --  Then: p1 shifted right, p2 down, p4 left, p3 up.
    --  Then: All points shifted left so p1 is the original p1.

    for i1 in 1 .. n - 1 loop
      for j1 in 1 .. n - 1 loop
        if map (i1, j1) = '#' then  --  Tree in top-left corner
          for size in 1 .. n - 1 loop
            for rot in 0 .. rot_max loop
              i2 := i1 + rot;
              if i2 <= n then
                j2 := j1 + size - rot;
                if j2 in 1 .. n and then map (i2, j2) = '#' then
                  i4 := i1 + size - rot;
                  j4 := j1        - rot;
                  if i4 in 1 .. n and then j4 in 1 .. n and then map (i4, j4) = '#'
                    --  Avoid p4 = (i4, j4) becoming a top-left point (-> double-counting)
                    --  Only p4 can cause this issue, because of both subtractions (... - rot).
                    and then (i4 > i1 or else j4 > j1)
                  then
                    i3 := i1 + size;
                    j3 := j1 + size - 2 * rot;
                    if i3 <= n and then j3 in 1 .. n and then map (i3, j3) = '#' then
                      s := s + 1;
                      if verbosity > 0 and then rot > 0 then
                        Put_Line
                          (+"(" & i1 & "," & j1 & "), " &
                            "(" & i2 & "," & j2 & "), " &
                            "(" & i3 & "," & j3 & "), " &
                            "(" & i4 & "," & j4 & "), size = " & size & ", rot = " & rot);
                        if verbosity > 1 then
                          display := (others => (others => '.'));
                          display (i1, j1) := '#';
                          display (i2, j2) := '#';
                          display (i3, j3) := '#';
                          display (i4, j4) := '#';
                          for i in 1 .. n loop
                            for j in 1 .. n loop
                              Put (display (i, j));
                            end loop;
                            New_Line;
                          end loop;
                        end if;
                      end if;
                    end if;
                  end if;
                end if;
              end if;
            end loop;
          end loop;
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
  if not compiler_test_mode then
    Do_Part (part_2);
  end if;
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
end AoC_2026_03;
