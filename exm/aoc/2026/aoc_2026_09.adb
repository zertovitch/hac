--  Solution to Advent of Code 2026, Day 9
------------------------------------------
--  Peaceful Parlor
--
--  https://adventofcode.com/2026/day/9
--  Copy of questions in: aoc_2026_09_questions.txt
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

procedure AoC_2026_09 is

  use AoC_Toolbox, HAT, Interfaces;

  --  input_name : constant VString := +"mini";  n : constant := 6; np1 : constant := 7;
  --  input_name : constant VString := +"maxi";  n : constant := 10; np1 : constant := 11;
  input_name : constant VString := +"aoc_2026_09"; n : constant := 140; np1 : constant := 141;

  map : array (0 .. np1, 0 .. np1) of Character;
  obstructions : Natural := 0;

  procedure Read_Data is
    f : File_Type;
    c : Character;
  begin
    Open (f, input_name & ".txt");
    for i in map'Range (1) loop
      for j in map'Range (2) loop
        if i in 1 .. n and j in 1 .. n then
          Get (f, c);
          if c = '#' then
            obstructions := obstructions + 1;
          end if;
        else
          c := '#';  --  Add a border to simplify processing
        end if;
        map (i, j) := c;
      end loop;
    end loop;
    Close (f);
  end Read_Data;

  r : array (Part_Type) of Integer_64;

  --  procedure Show is
  --  begin
  --    for i in 1 .. n loop
  --      for j in 1 .. n loop
  --        Put (map (i, j));
  --      end loop;
  --      New_Line;
  --    end loop;
  --    New_Line;
  --  end Show;

  function Eval return Integer_64 is
    total, t : Integer_64 := 0;
  begin
    for i in 1 .. n loop
      for j in 1 .. n loop
        case map (i, j) is
          when '|' => t := 2;
          when '-' => t := 3;
          when 'F' => t := 5;
          when '7' => t := 7;
          when 'L' => t := 11;
          when 'J' => t := 13;
          when others => t := 0;
        end case;
        total := total + t * (1 + Integer_64 (i - 1) + 1000 * Integer_64 (j - 1));
      end loop;
    end loop;
    return total;
  end Eval;

  procedure Do_Part_1 is

    procedure Complete is
      type Connection is (unclear, yes, no);
      top, left, right, bottom : Connection;
      change : Boolean;
      c : Character;
    begin
      loop
        change := False;
        for i in 1 .. n loop
          for j in 1 .. n loop
            if map (i, j) = '.' then

              case map (i - 1, j) is
                when '#' | '-' | 'L' | 'J' =>
                  top := no;
                when '|' | 'F' | '7' =>
                  top := yes;
                when others =>
                  top := unclear;
              end case;

              case map (i + 1, j) is
                when '#' | '-' | 'F' | '7' =>
                  bottom := no;
                when '|' | 'L' | 'J' =>
                  bottom := yes;
                when others =>
                  bottom := unclear;
              end case;

              case map (i, j - 1) is
                when '#' | '|' | 'J' | '7' =>
                  left := no;
                when '-' | 'L' | 'F' =>
                  left := yes;
                when others =>
                  left := unclear;
              end case;

              case map (i, j + 1) is
                when '#' | '|' | 'L' | 'F' =>
                  right := no;
                when '-' | 'J' | '7' =>
                  right := yes;
                when others =>
                  right := unclear;
              end case;

              c := '.';
              if (top = yes and bottom = yes) or (left = no and right = no) then
                c := '|';
              elsif (left = yes and right = yes) or (top = no and bottom = no) then
                c := '-';
              elsif (bottom = yes and right = yes) or (top = no and left = no) then
                c := 'F';
              elsif (bottom = yes and left = yes) or (top = no and right = no) then
                c := '7';
              elsif (top = yes and right = yes) or (left = no and bottom = no) then
                c := 'L';
              elsif (top = yes and left = yes) or (bottom = no and right = no) then
                c := 'J';
              end if;

              map (i, j) := c;
              if c /= '.' then
                change := True;
                map (i, j) := c;
              end if;

            end if;
          end loop;
        end loop;
        exit when not change;
      end loop;
    end Complete;

  begin
    Complete;
    r (part_1) := Eval;
  end Do_Part_1;

  procedure Do_Part_2 is

    free : array (0 .. np1, 0 .. np1) of Boolean;
    can_reach : array (Direction, Character) of Boolean;

    procedure Solve_DFS is

      n2 : constant Integer := n * n;
      solved : Boolean := False;

      procedure Explore (i, j : Positive; prev_dir : Direction; done : Positive) is
      begin

        if solved then
          return;
        end if;

        if done = n2 then
          solved := True;
          return;
        end if;

        free (i, j) := False;

        case map (i, j) is
          when '|' =>
            if free (i - 1, j) then
              Explore (i - 1, j, north, done + 1);
            elsif free (i + 1, j) then
              Explore (i + 1, j, south, done + 1);
            end if;

          when '-' =>
            if free (i, j - 1) then
              Explore (i, j - 1, west, done + 1);
            elsif free (i, j + 1) then
              Explore (i, j + 1, east, done + 1);
            end if;

          when 'F' =>
            if free (i + 1, j) then
              Explore (i + 1, j, south, done + 1);
            elsif free (i, j + 1) then
              Explore (i, j + 1, east, done + 1);
            end if;

          when '7' =>
            if free (i + 1, j) then
              Explore (i + 1, j, south, done + 1);
            elsif free (i, j - 1) then
              Explore (i, j - 1, west, done + 1);
            end if;

          when 'L' =>
            if free (i - 1, j) then
              Explore (i - 1, j, north, done + 1);
            elsif free (i, j + 1) then
              Explore (i, j + 1, east, done + 1);
            end if;

          when 'J' =>
            if free (i - 1, j) then
              Explore (i - 1, j, north, done + 1);
            elsif free (i, j - 1) then
              Explore (i, j - 1, west, done + 1);
            end if;

          when '.' =>
            --  Try possible directions
            if free (i - 1, j) and then can_reach (north, map (i - 1, j)) then
              case prev_dir is
                when north => map (i, j) := '|';
                when east  => map (i, j) := 'J';
                when west  => map (i, j) := 'L';
                when south => Put_Line ("Bug south,north");
              end case;
              Explore (i - 1, j, north, done + 1);
            end if;

            if free (i + 1, j) and then can_reach (south, map (i + 1, j))  then
              case prev_dir is
                when east  => map (i, j) := '7';
                when west  => map (i, j) := 'F';
                when south => map (i, j) := '|';
                when north => Put_Line ("Bug north-south");
              end case;
              Explore (i + 1, j, south, done + 1);
            end if;

            if free (i, j - 1) and then can_reach (west, map (i, j - 1)) then
              case prev_dir is
                when north => map (i, j) := '7';
                when west  => map (i, j) := '-';
                when south => map (i, j) := 'J';
                when east  => Put_Line ("Bug east-west");
              end case;
              Explore (i, j - 1, west, done + 1);
            end if;

            if free (i, j + 1) and then can_reach (east, map (i, j + 1)) then
              case prev_dir is
                when north => map (i, j) := 'F';
                when east  => map (i, j) := '-';
                when south => map (i, j) := 'L';
                when west  => Put_Line ("Bug west-east");
              end case;
              Explore (i, j + 1, east, done + 1);
            end if;

            if not solved then
              map (i, j) := '.';  --  Restore
            end if;

          when '#' =>
            Put_Line (+"Bug #, " & i & ',' & j & ", prev_dir= " & prev_dir'Image);

          when others =>
            Put_Line ("Bug others" & map (i, j));

        end case;

        free (i, j) := True;
      end Explore;

    begin
      Explore (1, 1, south, 1 + obstructions);
    end Solve_DFS;

  begin
    for i in map'Range (1) loop
      for j in map'Range (2) loop
        free (i, j) := map (i, j) /= '#';
      end loop;
    end loop;

    for d in Direction loop
      for c in Character loop
        can_reach (d, c) := False;
      end loop;
    end loop;
    can_reach (north, '|') := True;
    can_reach (south, '|') := True;
    can_reach (east,  '-') := True;
    can_reach (west,  '-') := True;
    can_reach (north, 'F') := True;
    can_reach (west,  'F') := True;
    can_reach (north, '7') := True;
    can_reach (east,  '7') := True;
    can_reach (south, 'L') := True;
    can_reach (west,  'L') := True;
    can_reach (south, 'J') := True;
    can_reach (east,  'J') := True;
    for d in Direction loop
      can_reach (d, '.') := True;
    end loop;

    Solve_DFS;

    r (part_2) := Eval;
  end Do_Part_2;

  compiler_test_mode : constant Boolean := Argument_Count >= 1;
  T0 : constant Time := Clock;

  dfs_max : constant := 10;

begin
  Read_Data;

  Do_Part_1;
  if n <= dfs_max then
    --  ^ For the large inputs, a localized DFS with detection of local cycles
    --    and the elimination of the related tiles seems to be the way to go.
    --
    --    Citation of someone who did *all* AoC puzzles (since the first on in 2015):
    --    "This is easily the worst experience I’ve had with an AoC puzzle."
    Do_Part_2;
  end if;

  if compiler_test_mode then
    if +r (part_1)'Image /= +" " & Argument (1)
    --  or
    --  +r (part_2)'Image /= +" " & Argument (2)
    then
      Set_Exit_Status (1);  --  Compiler test failed.
    end if;
  else
    Put_Line (+"Done in: " & (Clock - T0) & " seconds");
    Put_Line (+"Part 1:" & r (part_1)'Image);
    if n <= dfs_max then
      Put_Line (+"Part 2:" & r (part_2)'Image);
    end if;
    --  Part 1: validated by AoC: 8020142987. Large example: 1853455.
    --  Part 2: validated by AoC: .           Large example: 2663193.
  end if;
end AoC_2026_09;
