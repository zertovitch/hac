--  Solution to Advent of Code 2026, Day 11
-------------------------------------------
--  Sprawling Warehouse
--
--  https://adventofcode.com/2026/day/11
--  Copy of questions in: aoc_2026_11_questions.txt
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

procedure AoC_2026_11 is

  use AoC_Toolbox, HAT, Interfaces;

  type Op_Type is (plus, minus);
  type Cond_Type is (none, larger, smaller);

  type Row is record
    op   : Op_Type;
    cond : Cond_Type;
    x, y : Integer_64;
  end record;

  --  input_name : constant VString := +"mini";
  input_name : constant VString := +"aoc_2026_11";

  max_dumb : constant := 15;

  prog : array (1 .. 200) of Row;
  n : Natural := 0;

  --  r : array (Part_Type) of Integer;
  r : array (Part_Type) of VString;

  procedure Read_Data is
    s : VString;

    procedure Seek (what : Character; start : Positive; stop : out Positive) is
    begin
      for i in start .. Length (s) loop
        if Element (s, i) = what then
          stop := i;
          return;
        end if;
      end loop;
      stop := Length (s) + 1;
    end Seek;

    f : File_Type;
    cur, sep : Positive;
    acc : Integer_64;
    the_if : Natural;

  begin
    acc := 2026;

    Open (f, input_name & ".txt");
    while not End_Of_File (f) loop
      Get_Line (f, s);
      n := n + 1;
      cur := 7;  --  Skip "acc = ";
      case Element (s, cur) is
        when 'a' =>
          --  Example: acc = acc + 513
          prog (n).op := plus;
          cur := 13;
        when others =>
          --  Example: acc = 1538 - acc
          prog (n).op := minus;
      end case;
      Seek (' ', cur, sep);
      prog (n).x := Integer_64'Value (-Slice (s, cur, sep - 1));
      the_if := Index (s, "if");
      if the_if = 0 then
        prog (n).cond := none;
      elsif Element (s, the_if + 7) = '>' then
        prog (n).cond := larger;
      else
        prog (n).cond := smaller;
      end if;
      if prog (n).cond /= none then
        prog (n).y := Integer_64'Value (-Slice (s, the_if + 9, Length (s)));
      end if;

      if prog (n).cond = none
        or else (prog (n).cond = smaller and then acc < prog (n).y)
        or else (prog (n).cond = larger and then acc > prog (n).y)
      then
        case prog (n).op is
          when plus  => acc := prog (n).x + acc;
          when minus => acc := prog (n).x - acc;
        end case;
      end if;

    end loop;
    Close (f);
    r (part_1) := +"" & acc'Image;
  end Read_Data;

  verbose : constant Boolean := True;

  function Dumb return Natural is
    list : array (1 .. 1_000_000) of Integer_64;
    top : Natural := 1;

    procedure Insert (num : Integer_64) is
    begin
      for j in 1 .. top loop
        if num = list (j) then
          return;
        end if;
      end loop;
      top := top + 1;
      list (top) := num;
    end Insert;

  begin
    list (top) := 2026;

    Prog_Step :
    for i in reverse 1 .. n loop
      Number_List :
      for j in 1 .. top loop

        case prog (i).cond is

          when none =>
            case prog (i).op is
              when plus  => list (j) := list (j) - prog (i).x;
              when minus => list (j) := prog (i).x - list (j);
            end case;

          when smaller =>
            if list (j) > prog (i).x - prog (i).y then
              case prog (i).op is
                when plus  => Insert (list (j) - prog (i).x);
                when minus => Insert (prog (i).x - list (j));
              end case;
            end if;

          when larger =>
            if list (j) < prog (i).x - prog (i).y then
              case prog (i).op is
                when plus  => Insert (list (j) - prog (i).x);
                when minus => Insert (prog (i).x - list (j));
              end case;
            end if;
        end case;

      end loop Number_List;

      if verbose then
        Put (i); Put_Line (top);
        if top < 100 then
          for j in 1 .. top loop
            Put (list (j), 0); Put (' ');
          end loop;
          New_Line;
        end if;
      end if;

    end loop Prog_Step;

    return top;

  end Dumb;

  procedure Do_Part_2 is
  begin
    r (part_2) := +"" & Dumb;
  end Do_Part_2;

  compiler_test_mode : constant Boolean := Argument_Count >= 1;
  T0 : constant Time := Clock;

begin

  Read_Data;
  
  if n < max_dumb then
    --  Part 2 is possibly a 2 ** n tree of numbers. 
    --  Each of them must be tracked because there might be overlaps:
    --  you have to avoid double-counting.
    --  The input data is kind enough and obviously the possible numbers
    --  sit in intervals, so you need only to track intervals (and duplicate,
    --  merge them, etc.).
    --
    Do_Part_2;
  end if;

  if compiler_test_mode then
    if r (part_1) /= +' ' & Argument (1)
      --  or r (part_2) /= Argument (2) 
    then
      Set_Exit_Status (1);  --  Compiler test failed.
    end if;
  else
    Put_Line (+"Done in: " & (Clock - T0) & " seconds");
    Put_Line (+"Part 1:"  & r (part_1));
    if n < max_dumb then
      Put_Line (+"Part 2: " & r (part_2));
    end if;
    --  Part 1: validated by AoC: 20000939.
    --  Part 2: validated by AoC: .
  end if;
end AoC_2026_11;
