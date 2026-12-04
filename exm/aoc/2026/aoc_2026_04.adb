--  Solution to Advent of Code 2026, Day 4
------------------------------------------
--  Perilous Pier
--
--  https://adventofcode.com/2026/day/4
--  Copy of questions in: aoc_2026_04_questions.txt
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

procedure AoC_2026_04 is

  use AoC_Toolbox, HAT;

  --  input_name : constant VString := +"mini";
  input_name : constant VString := +"aoc_2026_04";

  --  r : array (Part_Type) of Integer;
  r : array (Part_Type) of VString;

  type Colour is (unknown, red, orange, yellow, green, blue, violet);

  type Bar_Code_Array is array (1 .. 25000) of Colour;

  type Bar_Code is record
    c   : Bar_Code_Array;
    len : Natural := 0;
  end record;

  function Min_Reprint_Cost (bc : Bar_Code) return Natural is
    i_code, i_pat : Positive;

    procedure Start (len_pat : Positive) is
    begin
      i_code := len_pat + 1;
      i_pat := 1;
    end Start;

    procedure Continue (len_pat : Positive) is
    begin
      i_code := i_code + 1;
      i_pat := i_pat + 1;
      if i_pat > len_pat then
        i_pat := 1;
      end if;
    end Continue;

    pat : Bar_Code_Array;
    match : Boolean;
  begin
    for len_pat in 1 .. bc.len loop

      --  !! HAC wish: slices!
      --  Copy the pattern on length len_pat.
      for i in 1 .. len_pat loop
        pat (i) := bc.c (i);
      end loop;

      match := True;
      Start (len_pat);
      while i_code <= bc.len loop
        if bc.c (i_code) = unknown then
          --  Don't care.
          Continue (len_pat);
        elsif pat (i_pat) = unknown then
          --  We have to use a known colour in that place in the pattern.
          pat (i_pat) := bc.c (i_code);
          --  Pattern has changed, we have to restart the matching:
          Start (len_pat);
        elsif pat (i_pat) = bc.c (i_code) then
          --  Matches so far.
          Continue (len_pat);
        else
          match := False;
          exit;
        end if;
      end loop;

      if match then
        return len_pat;
      end if;
    end loop;

    return bc.len;
  end Min_Reprint_Cost;

  procedure Read_Data is
    f : File_Type;
    s : VString;
    bc, big : Bar_Code;
    total_1 : Natural := 0;
  begin
    Open (f, input_name & ".txt");
    while not End_Of_File (f) loop
      Get_Line (f, s);
      bc.len := Length (s);
      for i in 1 .. bc.len loop
        case Element (s, i) is
          when 'r'    => bc.c (i) := red;
          when 'o'    => bc.c (i) := orange;
          when 'y'    => bc.c (i) := yellow;
          when 'g'    => bc.c (i) := green;
          when 'b'    => bc.c (i) := blue;
          when 'v'    => bc.c (i) := violet;
          when others => bc.c (i) := unknown;
        end case;
      end loop;

      total_1 := total_1 + Min_Reprint_Cost (bc);

      --  !! HAC wish: slices!
      --  Append bc to the big code.
      for i in 1 .. bc.len loop
        big.len := big.len + 1;
        big.c (big.len) := bc.c (i);
      end loop;

    end loop;
    Close (f);

    r (part_1) := +"" & total_1;
    r (part_2) := +"" & Min_Reprint_Cost (big);

  end Read_Data;

  compiler_test_mode : constant Boolean := Argument_Count >= 1;
  T0 : constant Time := Clock;

begin
  Read_Data;

  if compiler_test_mode then
    if r (part_1) /= Argument (1) or r (part_2) /= Argument (2) then
      Set_Exit_Status (1);  --  Compiler test failed.
    end if;
  else
    Put_Line (+"Done in: " & (Clock - T0) & " seconds");
    Put_Line (+"Part 1: " & r (part_1));
    Put_Line (+"Part 2: " & r (part_2));
    --  Part 1: validated by AoC: 8148.
    --  Part 2: validated by AoC: 1705.
  end if;
end AoC_2026_04;
