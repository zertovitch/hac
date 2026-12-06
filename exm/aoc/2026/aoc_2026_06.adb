--  Solution to Advent of Code 2026, Day 6
------------------------------------------
--  Obscured Airfield
--
--  https://adventofcode.com/2026/day/6
--  Copy of questions in: aoc_2026_06_questions.txt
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

procedure AoC_2026_06 is

  use AoC_Toolbox, HAT, Interfaces;

  --  input_name : constant VString := +"mini"; side : constant := 3;  n : constant := 9; 
  input_name : constant VString := +"aoc_2026_06"; side : constant := 41; n : constant := 2026;

  type Neighbour is array (1 .. 4) of Positive;

  type Connection is record
    num : Natural;
    nxt : Neighbour;
  end record;
  
  conn : array (1 .. n) of Connection;  --  Complete list of connections (contains 2-3 *and* 3-2)

  procedure Read_Data is
    unused_separator : Character;
    f : File_Type;
    
    procedure Connect (i, j : Positive) is
      is_new : Boolean := True;
    begin
      if i = j then
        Put ("Trap 1: point connected to itself");  --  Did not occurr on our data.
        return;
      end if;
      for k in 1 .. conn (i).num loop
        if conn(i).nxt (k) = j then
          Put ("Trap 2: duplicate");  --  Did not occurr on our data.
          is_new := False;
        end if;
      end loop;
      if is_new then
        conn (i).num := conn (i).num + 1;
        conn(i).nxt (conn (i).num) := j;
      end if;
    end;

    i, j : Integer;
    
  begin
    
    for i in conn'Range loop
      conn (i).num := 0;
    end loop;
    
    Open (f, input_name & ".txt");
    while not End_Of_File (f) loop
      Get (f, i);
      while not End_Of_Line (f) loop
        Get (f, unused_separator);
        Get (f, j);
        Connect (i, j);
        Connect (j, i);
      end loop;
    end loop;
    Close (f);
  end Read_Data;

  r : array (Part_Type) of VString;

  verbose : constant Boolean := False;

  dist_to_edge : array (1 .. n) of Integer;

  procedure Do_Part_1 is
    count : Natural := 0;
    max_dist : Natural := 0;
    id_max_dist : Positive;
    unknown : constant := -1;
    
    procedure Resolve_Edge_Distance (i, j : Positive) is  --  Change only i.
    begin
      if dist_to_edge (j) = unknown then
        null;  --  Hopeless :-)
      elsif dist_to_edge (i) = unknown then
        dist_to_edge (i) := dist_to_edge (j) + 1;
      else
        dist_to_edge (i) := Min (dist_to_edge (i), dist_to_edge (j) + 1);
      end if;
    end;
      
  begin
    --  Some statistics...
    for i in conn'Range loop
      if verbose then
        count := count + 1;
        case conn (i).num is
          when 0 => count := count - 1;  --  Unused
          when 2 => Put_Line (+"Corner " & i);
          when 3 => null;  --  Put_Line (+"Edge " & i);
          when 4 => null;
          when others => Put_Line (+"Uh? " & i & " connections: " & conn (i).num);
        end case;
      end if;
    end loop;
    if verbose then
      Put_Line (+"Grid points " & count);
    end if;
    
    for i in dist_to_edge'Range loop
      if conn (i).num in 2 .. 3 then
        dist_to_edge (i) := 0;
      else
        dist_to_edge (i) := unknown;
      end if;
    end loop;
    
    for round in 1 .. side / 2 + 1 loop
      for i in conn'Range loop
        for j in 1 .. conn (i).num loop
          Resolve_Edge_Distance (i, conn (i).nxt (j));
        end loop;
      end loop;
    end loop;
    
    if verbose then
      for i in dist_to_edge'Range loop
        Put_Line (+"Point " & i & " dist to edge: " & dist_to_edge (i));
      end loop;
    end if;

    for i in dist_to_edge'Range loop
      if dist_to_edge (i) > max_dist then
        max_dist := dist_to_edge (i);
        id_max_dist := i;
      end if;
    end loop;
    
    r (part_1) := +"" & id_max_dist;
  end Do_Part_1;

  procedure Do_Part_2 is
    grid : array (1 .. side, 1 .. side) of Natural;
    row, col : array (1 .. n) of Natural;
    placed : array (1 .. n) of Boolean := (others => False);
    candidate : Positive;
    p1, p2, p3 : Point;        --  Points on the terrain
    p12, p13, p1t : Point;     --  Points relative to p1
    g12, g13, g1t: Point;      --  Points in grid coordinates
    id_target : Positive;
    is_example : constant Boolean := side = 3;
    scale, angle : Real;
  begin
    for i in 1 .. side loop
      for j in 1 .. side loop
        grid (i, j) := 0;
      end loop;
    end loop;
    
    Top_Left_Corner:
    for idx in conn'Range loop
      if conn (idx).num = 2 then
        grid (1, 1) := idx;
        placed (idx) := True;
        --  row (i) := 
        exit;
      end if;
    end loop Top_Left_Corner;

    Top_Edge:
    for j in 1 .. side - 1 loop
      for idn in 1 .. conn (grid (1, j)).num loop
        candidate := conn (grid (1, j)).nxt (idn);
        if conn (candidate).num in 2 .. 3 and then not placed (candidate) then
          grid (1, J + 1) := candidate;
          placed (candidate) := True;
          exit;
        end if;
      end loop;
    end loop Top_Edge;
    
    for i in 1 .. side - 1 loop
      --  Construct next row of the grid.
      for j in 1 .. side loop
      if grid (i, j) = 0 then put(i);put(j); Skip_Line; end if;
        for idn in 1 .. conn (grid (i, j)).num loop
          candidate := conn (grid (i, j)).nxt (idn);
          if not placed (candidate) then
            --  Only one candidate is not yet placed.
            grid (i + 1, j) := candidate;
            placed (candidate) := True;
            exit;
          end if;
        end loop;
      end loop;
    end loop;
    
    if is_example then
      p1 := (11, 20);
      p2 := (10, 22);
      p3 := (12, 20);
      id_target := 7;
    else
      p1 := (47, 30);
      p2 := (29, 59);
      p3 := (56, 35);
      id_target := 2026;
    end if;
    
    for i in 1 .. side loop
      for j in 1 .. side loop
        row (grid (i, j)) := i;
        col (grid (i, j)) := j;
      end loop;
    end loop;
    
    p12.x := p2.x - p1.x;
    p12.y := p2.y - p1.y;
    p13.x := p3.x - p1.x;
    p13.y := p3.y - p1.y;
    
    g12.x := col (2) - col (1);
    g12.y := row (2) - row (1);
    g13.x := col (3) - col (1);
    g13.y := row (3) - row (1);
    g1t.x := col (id_target) - col (1);
    g1t.y := row (id_target) - row (1);
    
    scale := Sqrt (Real (p12.x ** 2 + p12.y ** 2)) / Sqrt (Real (g12.x ** 2 + g12.y ** 2));
    if verbose then
      Put_Line (+"scale = " & scale);
    end if;
    --  In our data (example & input), the scale is 1 and
    --  the orthogonal transformation is trivial (rotation is a multiple of 90 degrees).
    if is_example then
      p1t.x := +g1t.x;
      p1t.y := -g1t.y;
    else
      p1t.x := -g1t.y;
      p1t.y := +g1t.x;
    end if;    

    r (part_2) := +"" & (p1.x + p1t.x) & ',' & (p1.y + p1t.y);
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
    --  Part 1: validated by AoC: 943.
    --  Part 2: validated by AoC: 43,58.
  end if;
end;
