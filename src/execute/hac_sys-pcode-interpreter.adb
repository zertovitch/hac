with HAC_Sys.Co_Defs,
     HAC_Sys.Interfacing,
     HAC_Sys.PCode.Interpreter.Calls,
     HAC_Sys.PCode.Interpreter.Composite_Data,
     HAC_Sys.PCode.Interpreter.Exceptions,
     HAC_Sys.PCode.Interpreter.In_Defs,
     HAC_Sys.PCode.Interpreter.Multi_Statement,
     HAC_Sys.PCode.Interpreter.Operators,
     HAC_Sys.PCode.Interpreter.Tasking;

with HAT;

with Ada.Characters.Handling,
     Ada.Command_Line,
     Ada.Exceptions,
     Ada.IO_Exceptions;

package body HAC_Sys.PCode.Interpreter is

  procedure Interpret (
    BD          : in out Builder.Build_Data;  --  Everything is compiled and ready to run
    Post_Mortem :    out Post_Mortem_Data
  )
  is
    ND : In_Defs.Interpreter_Data;
    CD : Co_Defs.Compiler_Data renames BD.CD.all;

    use Co_Defs, Defs, In_Defs, Exceptions;

    procedure Pop (Amount : Positive := 1) is  begin Pop (ND, Amount); end Pop;
    procedure Push (Amount : Positive := 1) is begin Push (ND, Amount); end Push;

    procedure Start_Interpreter is
    begin
      ND.S             := new Stack_Type;
      ND.PS            := Running;
      ND.Start_Time    := Ada.Calendar.Clock;
      ND.Snap          := False;
      ND.SWITCH        := False;           --  invoke scheduler on next cycle flag
      ND.SYSCLOCK      := ND.Start_Time;
      ND.TIMER         := ND.SYSCLOCK;     --  set to end of current task's time slice
      ND.feedback_tick := 1;
      Tasking.Init_main_task (BD.CD.all, ND);
      Tasking.Init_other_tasks (BD.CD.all, ND);
      Post_Mortem.Max_Stack_Usage := 0;
    end Start_Interpreter;

    procedure Do_HAT_Function is
      Curr_TCB : Task_Control_Block renames ND.TCB (ND.CurTask);
      Top_Item : General_Register renames ND.S (Curr_TCB.T);
      Code : constant SF_Code := SF_Code'Val (ND.IR.Y);
      use type Operand_1_Type;
    begin
      case Code is
        when SF_File_or_Console_Information =>
          if ND.IR.X = 0 then  --  Niladic File info function -> abstract console
            Push;
            case SF_File_or_Console_Information (Code) is
              when SF_EOF  => ND.S (Curr_TCB.T).I := Boolean'Pos (Console.End_Of_File);
              when SF_EOLN => ND.S (Curr_TCB.T).I := Boolean'Pos (Console.End_Of_Line);
            end case;
          else
            case SF_File_or_Console_Information (Code) is
              when SF_EOF =>
                ND.S (Curr_TCB.T).I := Boolean'Pos (HAT.End_Of_File (ND.S (Curr_TCB.T).Txt.all));
              when SF_EOLN =>
                ND.S (Curr_TCB.T).I := Boolean'Pos (HAT.End_Of_Line (ND.S (Curr_TCB.T).Txt.all));
            end case;
          end if;
        when SF_Argument =>
          --  The stack top item may change its type here.
          declare
            arg_i : constant Integer := Integer (Top_Item.I);
          begin
            if arg_i not in 1 .. System_Calls.Argument_Count then
              Raise_Standard (ND, VME_Constraint_Error,
                "Argument number not in 1 .. Argument_Count", True);
            end if;
            Top_Item := GR_VString (System_Calls.Argument (arg_i));
          end;
        when SF_Argument_Count =>
          Push;  --  Niladic function, needs to push a new item (their own result).
          ND.S (Curr_TCB.T).I := HAC_Integer (System_Calls.Argument_Count);
        when SF_Command_Name =>
          Push;  --  Niladic function, needs to push a new item (their own result).
          ND.S (Curr_TCB.T) := GR_VString (System_Calls.Command_Name);
        when SF_Directory_Separator =>
          Push;  --  Niladic function, needs to push a new item (their own result).
          ND.S (Curr_TCB.T).I := Character'Pos (System_Calls.Directory_Separator);
        when SF_Current_Directory =>
          Push;  --  Niladic function, needs to push a new item (their own result).
          ND.S (Curr_TCB.T) := GR_VString (HAT.Current_Directory);
        when SF_Get_Needs_Skip_Line =>
          Push;  --  Niladic function, needs to push a new item (their own result).
          ND.S (Curr_TCB.T).I := Boolean'Pos (Console.Get_Needs_Skip_Line);
        when others =>
          Operators.Do_SF_Operator (BD, ND);  --  Doesn't need generic stuff.
      end case;
    end Do_HAT_Function;

    procedure Do_Text_Read (Code : SP_Code) is
      CH : Character;
      Curr_TCB : Task_Control_Block renames ND.TCB (ND.CurTask);
      Out_Param : constant Index := Index (ND.S (Curr_TCB.T).I);
      Typ : Typen;
      Immediate : constant Boolean := Code = SP_Get_Immediate;
      FP : File_Ptr;
      String_Length_Decoding : Operand_2_Type;
      use type Operand_2_Type;
    begin
      Typ := Typen'Val (ND.IR.Y mod (2 ** Typen'Size));
      if Code in SP_Get .. SP_Get_Line then
        --  The End_Of_File_Console check is skipped here (disturbs GNAT's run-time).
        case Typ is
          when Ints     => Console.Get (ND.S (Out_Param).I);
          when Floats   =>
            ND.S (Out_Param) := GR_Real (0.0);  --  First, switch type to Floats.
            Console.Get (ND.S (Out_Param).R);
          when VStrings => ND.S (Out_Param) := GR_VString (Console.Get_Line);
          when Chars    =>
            if Immediate then
              Console.Get_Immediate (CH);
            else
              Console.Get (CH);
            end if;
            ND.S (Out_Param).I := Character'Pos (CH);
          when Arrays =>
            --  We have a String, with a given length.
            String_Length_Decoding := ND.IR.Y / (2 ** Typen'Size);
            for i in 1 .. Index (String_Length_Decoding) loop
              Console.Get (CH);
              ND.S (Out_Param + i - 1).I := Character'Pos (CH);
            end loop;
          when others =>
            null;
        end case;
        if Code = SP_Get_Line and Typ /= VStrings then
          Console.Skip_Line;
        end if;
        Pop;
      else
        FP := ND.S (Curr_TCB.T - 1).Txt;
        if Ada.Text_IO.End_Of_File (FP.all) then
          raise VM_End_Error;
        end if;
        case Typ is
          when Ints =>
            Defs.IIO.Get (FP.all, ND.S (Out_Param).I);
          when Floats =>
            declare
              the_value : Defs.HAC_Float;
            begin
              Defs.RIO.Get (FP.all, the_value);
              ND.S (Out_Param) := GR_Real (the_value);
            end;
          when Chars =>
            Ada.Text_IO.Get (FP.all, CH);
            ND.S (Out_Param).I := Character'Pos (CH);
          when VStrings =>
            ND.S (Out_Param) := GR_VString (Ada.Text_IO.Get_Line (FP.all));
          when Arrays =>
            --  We have a String, with a given length.
            String_Length_Decoding := ND.IR.Y / (2 ** Typen'Size);
            for i in 1 .. Index (String_Length_Decoding) loop
              --  A.10.7 (15): "Determines the length of the given string and
              --  attempts that number of Get operations for successive
              --  characters of the string (in particular, no operation
              --  is performed if the string is null)."
              if Ada.Text_IO.End_Of_File (FP.all) then
                raise VM_End_Error;
              end if;
              Ada.Text_IO.Get (FP.all, CH);
              ND.S (Out_Param + i - 1).I := Character'Pos (CH);
            end loop;
          when others =>
            null;
        end case;
        if Code = SP_Get_Line_File and Typ /= VStrings then
          Ada.Text_IO.Skip_Line (FP.all);
        end if;
        Pop (2);
      end if;
      ND.SWITCH := True;  --  give up control when doing I/O
    exception
      when E : Constraint_Error =>
        Raise_Standard (ND, VME_Constraint_Error, Ada.Exceptions.Exception_Message (E), True);
      when E : Ada.IO_Exceptions.Data_Error =>
        Raise_Standard (ND, VME_Data_Error, Ada.Exceptions.Exception_Message (E), True);
    end Do_Text_Read;

    procedure Do_Write_Formatted (Code : SP_Code) is
      Curr_TCB : Task_Control_Block renames ND.TCB (ND.CurTask);
      FP       : File_Ptr;
      item_typ : constant Typen := Typen'Val (ND.IR.Y);
      --  Parameters used: see default_extra_put_param in HAC.Parser.Standard_Procedures.
      all_params : Positive;
      pos : Positive := 1;
      len : Natural  := 0;
      use Ada.Text_IO;
    begin
      case item_typ is
        when Ints            => all_params := 3;
        when Floats          => all_params := 4;
        when Bools           => all_params := 2;
        when String_Literals => all_params := 2;  --  Position and length
                                pos := Integer (ND.S (Curr_TCB.T).I);
                                len := Integer (ND.S (Curr_TCB.T - 1).I);
        when Arrays          => all_params := 2;  --  Address and size
        when others          => all_params := 1;  --  Chars, VStrings, ...
      end case;
      if Code in SP_Put .. SP_Put_Line then
        case item_typ is
          when Ints =>
            Console.Put
              (I     =>              ND.S (Curr_TCB.T - 2).I,
               Width => Field       (ND.S (Curr_TCB.T - 1).I),
               Base  => Number_Base (ND.S (Curr_TCB.T).I));
          when Floats =>
            Console.Put
              (F    =>        ND.S (Curr_TCB.T - 3).R,
               Fore => Field (ND.S (Curr_TCB.T - 2).I),
               Aft  => Field (ND.S (Curr_TCB.T - 1).I),
               Exp  => Field (ND.S (Curr_TCB.T).I));
          when Bools =>
            Console.Put
              (B     => Boolean'Val (ND.S (Curr_TCB.T - 1).I),
               Width => Field       (ND.S (Curr_TCB.T).I));
               --  !! But there is also a "Set" parameter.
          when Chars =>
            Console.Put (Character'Val (ND.S (Curr_TCB.T).I));
          when VStrings |
               Strings_as_VStrings =>
            Console.Put (HAT.VStr_Pkg.To_String (ND.S (Curr_TCB.T).V));
          when String_Literals =>
            Console.Put (CD.Strings_Constants_Table (pos .. pos + len - 1));
          when Arrays =>
            Console.Put
              (Get_String_from_Stack
                (ND,
                 Integer (ND.S (Curr_TCB.T - 1).I),
                 Integer (ND.S (Curr_TCB.T).I)));
          when others =>
            null;
        end case;
        if Code = SP_Put_Line then
          Console.New_Line;
        end if;
      else
        FP := ND.S (Curr_TCB.T - all_params).Txt;
        case item_typ is
          when Ints =>
            IIO.Put
              (FP.all,
               Item  =>              ND.S (Curr_TCB.T - 2).I,
               Width => Field       (ND.S (Curr_TCB.T - 1).I),
               Base  => Number_Base (ND.S (Curr_TCB.T).I));
          when Floats =>
            RIO.Put
              (FP.all,
               Item =>        ND.S (Curr_TCB.T - 3).R,
               Fore => Field (ND.S (Curr_TCB.T - 2).I),
               Aft  => Field (ND.S (Curr_TCB.T - 1).I),
               Exp  => Field (ND.S (Curr_TCB.T).I));
          when Bools =>
            BIO.Put
              (FP.all,
               Item  => Boolean'Val (ND.S (Curr_TCB.T - 1).I),
               Width => Field       (ND.S (Curr_TCB.T).I));
               --  !! But there is also a "Set" parameter.
          when Chars =>
            HAT.Put (FP.all, Character'Val (ND.S (Curr_TCB.T).I));
          when VStrings |
               Strings_as_VStrings =>
            HAT.Put (FP.all, HAT.VStr_Pkg.To_String (ND.S (Curr_TCB.T).V));
          when String_Literals     =>
            HAT.Put (FP.all, CD.Strings_Constants_Table (pos .. pos + len - 1));
          when Arrays =>
            HAT.Put
              (FP.all,
               Get_String_from_Stack
                 (ND,
                  Integer (ND.S (Curr_TCB.T - 1).I),
                  Integer (ND.S (Curr_TCB.T).I)));
          when others =>
            null;
        end case;
        if Code = SP_Put_Line_File then
          Ada.Text_IO.New_Line (FP.all);
        end if;
        all_params := all_params + 1;  --  Count the file parameter for popping.
      end if;
      Pop (all_params);
      ND.SWITCH := True;  --  give up control when doing I/O
    end Do_Write_Formatted;

    procedure Do_Code_for_Automatic_Initialization is
      Curr_TCB : Task_Control_Block renames ND.TCB (ND.CurTask);
      Var_Addr : constant Index := Index (ND.S (Curr_TCB.T).I);
    begin
      case Typen'Val (ND.IR.Y) is
        when VStrings   => ND.S (Var_Addr) := GR_VString (HAT.Null_VString);
        when Text_Files => Allocate_Text_File (ND, ND.S (Var_Addr));
        when others     => null;
      end case;
      Pop;
    end Do_Code_for_Automatic_Initialization;

    procedure Do_HAT_Procedure is
      Code : constant SP_Code := SP_Code'Val (ND.IR.X);
      Curr_TCB : Task_Control_Block renames ND.TCB (ND.CurTask);
      Top_Item     : General_Register renames ND.S (Curr_TCB.T);
      Top_M_1_Item : General_Register renames ND.S (Curr_TCB.T - 1);
      Top_M_2_Item : General_Register renames ND.S (Curr_TCB.T - 2);
      use HAT.VStr_Pkg;
      use type Defs.HAC_Integer;
      Lines : Ada.Text_IO.Positive_Count;
      Shell_Exec_Result : Integer;
      --
      --  !!  Workaround for the non-initialization of files in records
      --      and arrays (bug #2). We can remove this late initialization
      --      when general implicit initialization (including for composite
      --      types: arrays, records) is implemented.
      --      When the memory cell already contains a Text_Files,
      --      if the previous owner forgot to close the file, we get
      --      a Status_Error instead of a Use_Error.
      --
      procedure Switch_to_Text_Files (M : in out General_Register) is
      begin
        if M.Special /= Defs.Text_Files then
          Allocate_Text_File (ND, M);
        end if;
      end Switch_to_Text_Files;

      procedure Switch_to_Directory_Searches (M : in out General_Register) is
      begin
        if M.Special /= Defs.Search_Types then
          Allocate_Search_Type (ND, M);
        end if;
      end Switch_to_Directory_Searches;

      procedure Switch_to_Directory_Entries (M : in out General_Register) is
      begin
        if M.Special /= Defs.Directory_Entry_Types then
          Allocate_Directory_Entry_Type (ND, M);
        end if;
      end Switch_to_Directory_Entries;

      through : Integer;

    begin

      case Code is
        when SP_Copy_File        => HAT.Copy_File (Top_M_1_Item.V, Top_Item.V);
        when SP_Create_Directory => HAT.Create_Directory (Top_Item.V);
        when SP_Create_Path      => HAT.Create_Path (Top_Item.V);
        when SP_Delete_Directory => HAT.Delete_Directory (Top_Item.V);
        when SP_Delete_File      => HAT.Delete_File (Top_Item.V);
        when SP_Rename           => HAT.Rename (Top_M_1_Item.V, Top_Item.V);
        when SP_Set_Directory    => HAT.Set_Directory (Top_Item.V);
        when SP_Set_Env          => HAT.Set_Env (Top_M_1_Item.V, Top_Item.V);
        when SP_Set_Exit_Status  => HAT.Set_Exit_Status (Integer (Top_Item.I));

        when SP_Start_Search =>
          declare
            Top_M_3_Item : General_Register renames ND.S (Curr_TCB.T - 3);
            Top_M_4_Item : General_Register renames ND.S (Curr_TCB.T - 4);
            Top_M_5_Item : General_Register renames ND.S (Curr_TCB.T - 5);
          begin
            Switch_to_Directory_Searches (ND.S (Defs.Index (Top_M_5_Item.I)));
            HAT.Start_Search
              (Search    => ND.S (Defs.Index (Top_M_5_Item.I)).search.all,
               Directory => Top_M_4_Item.V,
               Pattern   => Top_M_3_Item.V,
               Filter    =>
                 (HAT.Directory     => Top_M_2_Item.I /= 0,
                  HAT.Ordinary_File => Top_M_1_Item.I /= 0,
                  HAT.Special_File  => Top_Item.I /= 0));
          end;

        when SP_End_Search   =>
          Check_Discriminant_Type (ND.S (Defs.Index (Top_Item.I)), Defs.Search_Types);
          HAT.End_Search (ND.S (Defs.Index (Top_Item.I)).search.all);

        when SP_Get_Next_Entry  =>
          Check_Discriminant_Type (ND.S (Defs.Index (Top_M_1_Item.I)), Defs.Search_Types);
          Switch_to_Directory_Entries (ND.S (Defs.Index (Top_Item.I)));
          HAT.Get_Next_Entry
            (ND.S (Defs.Index (Top_M_1_Item.I)).search.all,
             ND.S (Defs.Index (Top_Item.I)).dir_entry.all);

        when SP_Set_VM_Variable  =>
          Interfacing.Set_VM_Variable
            (BD, To_String (Top_M_1_Item.V), To_String (Top_Item.V));

        when SP_Delete =>
          through := Integer (Top_Item.I);
          if through > HAT.Length (ND.S (Defs.Index (Top_M_2_Item.I)).V) then
            Raise_Standard
              (ND, VME_Index_Error,
               "Delete: Through, " & through'Image &
               ", is larger than Length (Source)", True);
          end if;
          HAT.Delete
            (Source  => ND.S (Defs.Index (Top_M_2_Item.I)).V,
             From    => Integer (Top_M_1_Item.I),
             Through => through);
        --
        when SP_Create =>
          Switch_to_Text_Files (ND.S (Defs.Index (Top_M_1_Item.I)));
          HAT.Create (ND.S (Defs.Index (Top_M_1_Item.I)).Txt.all, Top_Item.V);
        when SP_Open =>
          Switch_to_Text_Files (ND.S (Defs.Index (Top_M_1_Item.I)));
          HAT.Open (ND.S (Defs.Index (Top_M_1_Item.I)).Txt.all, Top_Item.V);
        when SP_Append =>
          Switch_to_Text_Files (ND.S (Defs.Index (Top_M_1_Item.I)));
          HAT.Append (ND.S (Defs.Index (Top_M_1_Item.I)).Txt.all, Top_Item.V);

        when SP_Close =>
          Check_Discriminant_Type (ND.S (Defs.Index (Top_Item.I)), Defs.Text_Files);
          HAT.Close (ND.S (Defs.Index (Top_Item.I)).Txt.all);

        when SP_Push_Abstract_Console =>
          Push;
          ND.S (Curr_TCB.T) := GR_Abstract_Console;
        when SP_Get | SP_Get_Immediate | SP_Get_Line | SP_Get_File | SP_Get_Line_File =>
          Do_Text_Read (Code);
        when SP_Put .. SP_Put_Line_File =>
          Do_Write_Formatted (Code);
        when SP_New_Line =>
          Lines := Ada.Text_IO.Positive_Count (Top_Item.I);
          if Top_M_1_Item.Txt = Abstract_Console then
            Console.New_Line (Lines);
          else
            HAT.New_Line (Top_M_1_Item.Txt.all, Lines);
          end if;
        when SP_Skip_Line =>
          Lines := Ada.Text_IO.Positive_Count (Top_Item.I);
          if Top_M_1_Item.Txt = Abstract_Console then
            --  The End_Of_File_Console check is skipped here (disturbs GNAT's run-time).
            Console.Skip_Line (Lines);
          elsif HAT.End_Of_File (Top_M_1_Item.Txt.all) then
            raise VM_End_Error;
          else
            HAT.Skip_Line (Top_M_1_Item.Txt.all, Lines);
          end if;
          ND.feedback_tick := 0;  --  Force feedback before next instruction.
        when SP_Shell_Execute_without_Result =>
          declare
            Command : constant String := To_String (Top_Item.V);
          begin
            System_Calls.Shell_Execute (Command, Shell_Exec_Result);
          end;
        when SP_Shell_Execute_with_Result =>
          declare
            Command        : constant String     := To_String (Top_M_1_Item.V);
            Result_Address : constant Defs.Index := Defs.Index (Top_Item.I);
          begin
            System_Calls.Shell_Execute (Command, Shell_Exec_Result);
            ND.S (Result_Address).I := Defs.HAC_Integer (Shell_Exec_Result);
          end;
        when SP_Shell_Execute_Output =>
          declare
            Command           : constant String     := To_String (Top_M_1_Item.V);
            Output_Address    : constant Defs.Index := Defs.Index (Top_Item.I);
            Shell_Exec_Output : HAT.VString;
          begin
            System_Calls.Shell_Execute_Output (Command, Shell_Exec_Result, Shell_Exec_Output);
            ND.S (Output_Address) := GR_VString (Shell_Exec_Output);
          end;
        when SP_Shell_Execute_Result_Output =>
          declare
            Command           : constant String     := To_String (Top_M_2_Item.V);
            Result_Address    : constant Defs.Index := Defs.Index (Top_M_1_Item.I);
            Output_Address    : constant Defs.Index := Defs.Index (Top_Item.I);
            Shell_Exec_Output : HAT.VString;
          begin
            System_Calls.Shell_Execute_Output (Command, Shell_Exec_Result, Shell_Exec_Output);
            ND.S (Result_Address).I := Defs.HAC_Integer (Shell_Exec_Result);
            ND.S (Output_Address)   := GR_VString (Shell_Exec_Output);
          end;
        when SP_Randomize =>
          HAT.Randomize;
        when SP_Random_Seed =>
          HAT.Random_Seed (Integer (Top_Item.I mod (2 ** (Integer'Size - 1))));
        when SP_Wait | SP_Signal | SP_Priority | SP_InheritP | SP_Quantum =>
          null;
      end case;

      --  Release the stack after the job:
      case Code is
        when SP_Push_Abstract_Console |
             SP_Get | SP_Get_File | SP_Get_Immediate | SP_Get_Line | SP_Get_Line_File |
             SP_Put | SP_Put_File | SP_Put_Line | SP_Put_Line_File |
             SP_Randomize |
             SP_Wait | SP_InheritP | SP_Signal | SP_Quantum | SP_Priority
        =>
          null;  --  Nothing to pop, or already popped.

        when SP_Close | SP_Delete_File | SP_Set_Directory | SP_End_Search |
             SP_Create_Directory | SP_Delete_Directory | SP_Create_Path |
             SP_Set_Exit_Status |
             SP_Shell_Execute_without_Result |
             SP_Random_Seed
        =>
          Pop;

        when SP_Open | SP_Append | SP_Create | SP_Set_Env | SP_Copy_File |
             SP_Rename | SP_Get_Next_Entry |
             SP_New_Line | SP_Skip_Line |
             SP_Shell_Execute_with_Result | SP_Shell_Execute_Output |
             SP_Set_VM_Variable
        =>
          Pop (2);

        when SP_Shell_Execute_Result_Output | SP_Delete =>
          Pop (3);

        when SP_Start_Search =>
          Pop (6);

      end case;
      ND.SWITCH := True;  --  give up control when doing I/O
    exception
      when Ada.Text_IO.Name_Error =>
        case Code is
          when SP_Open | SP_Create | SP_Append =>
            Raise_Standard (ND, VME_Name_Error,
              "File not found, or invalid name: " & To_String (Top_Item.V), True);
          when others =>
            Raise_Standard (ND, VME_Name_Error, Stop_Current_Instruction => True);
        end case;
      when E : Ada.Text_IO.Mode_Error =>
        Raise_Standard (ND, VME_Mode_Error, Ada.Exceptions.Exception_Message (E));
      when E : Ada.Text_IO.Status_Error =>
        case Code is
          when SP_Open | SP_Create | SP_Append =>
            Raise_Standard (ND, VME_Status_Error, "File already open", True);
          when SP_Close =>
            Raise_Standard (ND, VME_Status_Error, "File not open", True);
          when others =>
            Raise_Standard (ND, VME_Status_Error, "File not open? [" &
              Ada.Exceptions.Exception_Message (E) & ']', True);
        end case;
      when Ada.Text_IO.Use_Error =>
        case Code is
          when SP_Open | SP_Create | SP_Append =>
            Raise_Standard (ND, VME_Use_Error,
              "Cannot access file: " & To_String (Top_Item.V), True);
          when others =>
            Raise_Standard (ND, VME_Use_Error, Stop_Current_Instruction => True);
        end case;
    end Do_HAT_Procedure;

    procedure Add_Stack_Trace_Line (Offset : Natural) is
      Curr_TCB : Task_Control_Block renames ND.TCB (ND.CurTask);
      D : Debug_Info renames CD.ObjCode (Curr_TCB.PC - Offset).D;
      use HAT.VStr_Pkg, Ada.Containers;
      --  Limit huge trace-backs (likely, recursive calls):
      max_trace_back_length : constant := 500;
    begin
      if D.Full_Block_Id /= Universe
        and then Curr_TCB.Exception_Info.ST_Message.Length < max_trace_back_length
      then
        Curr_TCB.Exception_Info.ST_Message.Append (D);
      end if;
    end Add_Stack_Trace_Line;

    procedure Fetch_Instruction with Inline is
      Curr_TCB : Task_Control_Block renames ND.TCB (ND.CurTask);
    begin
      if ND.PS = Exception_Raised then
        --  "Raised" flag is up, we just skip everything
        --  except a final return and the start of the
        --  optional exception handler.
        --  !! To do: add an exception handler NOP instruction.
        --  !! To do: skip the intermediate return's, otherwise
        --     the exception handler won't be reached.
        while not OK_for_Exception (CD.ObjCode (Curr_TCB.PC).F) loop
          Curr_TCB.PC := Curr_TCB.PC + 1;
        end loop;
      end if;
      ND.IR := CD.ObjCode (Curr_TCB.PC);
      Curr_TCB.PC := Curr_TCB.PC + 1;
    end Fetch_Instruction;

    procedure Execute_Current_Instruction is
      Curr_TCB : Task_Control_Block renames ND.TCB (ND.CurTask);
      IR : Order renames ND.IR;
      use type HAC_Integer;
      --
      procedure Do_Atomic_Data_Push_Operation with Inline is
        Base                : constant Index := Curr_TCB.DISPLAY (Nesting_Level (IR.X));
        Address_of_Variable : constant Index := Base + Index (IR.Y);
      begin
        Push;
        case Atomic_Data_Push_Opcode (ND.IR.F) is
          when k_Push_Address =>
            --  Push "v'Access" of variable v
            ND.S (Curr_TCB.T).I := HAC_Integer (Address_of_Variable);
          when k_Push_Value =>
            --  Push variable v's value.
            ND.S (Curr_TCB.T) := ND.S (Address_of_Variable);
          when k_Push_Discrete_Value =>
            --  Push variable v's discrete value.
            ND.S (Curr_TCB.T).I := ND.S (Address_of_Variable).I;
          when k_Push_Indirect_Value =>
            --  Push "v.all" (variable v contains an access).
            ND.S (Curr_TCB.T) := ND.S (Index (ND.S (Address_of_Variable).I));
          when k_Push_Indirect_Discrete_Value =>
            --  Discrete variant of k_Push_Indirect_Value.
            ND.S (Curr_TCB.T).I := ND.S (Index (ND.S (Address_of_Variable).I)).I;
        end case;
      end Do_Atomic_Data_Push_Operation;
      --
      procedure Do_Literal_Push_Operation with Inline is
      begin
        Push;
        case Literal_Push_Opcode (ND.IR.F) is
          when k_Push_Discrete_Literal =>
            --  Literal: discrete value (Integer, Character, Boolean, Enum)
            ND.S (Curr_TCB.T).I := IR.Y;
          when k_Push_Float_Literal =>
            ND.S (Curr_TCB.T) := GR_Real (CD.Float_Constants_Table (Integer (IR.Y)));
          when k_Push_Float_First =>
            ND.S (Curr_TCB.T) := GR_Real (HAC_Float'First);
          when k_Push_Float_Last =>
            ND.S (Curr_TCB.T) := GR_Real (HAC_Float'Last);
        end case;
      end Do_Literal_Push_Operation;
      --
      procedure Do_Swap is
        temp : constant General_Register := ND.S (Curr_TCB.T);
      begin
        ND.S (Curr_TCB.T)     := ND.S (Curr_TCB.T - 1);
        ND.S (Curr_TCB.T - 1) := temp;
      end Do_Swap;
      --
      procedure Check_Lower (bound : HAC_Integer; TYP : Typen; Ref : Index) is
      pragma Inline (Check_Lower);
      begin
        if ND.S (Curr_TCB.T).I < bound then
          raise VM_Out_of_Range
            with
              ": value " &
              Discrete_Image (CD, ND.S (Curr_TCB.T).I, TYP, Ref) &
              " is below destination (sub)type's lower bound, " &
              Discrete_Image (CD, bound, TYP, Ref);
        end if;
      end Check_Lower;
      --
      procedure Check_Upper (bound : HAC_Integer; TYP : Typen; Ref : Index) is
      pragma Inline (Check_Upper);
      begin
        if ND.S (Curr_TCB.T).I > bound then
          raise VM_Out_of_Range
            with
              ": value " &
              Discrete_Image (CD, ND.S (Curr_TCB.T).I, TYP, Ref) &
              " is above destination (sub)type's upper bound, " &
              Discrete_Image (CD, bound, TYP, Ref);
        end if;
      end Check_Upper;
      --
      procedure Do_Jump with Inline is
      begin
        if IR.Y < 0 then
          raise Abnormal_Termination with "Unpatched jump address";
        end if;
        Curr_TCB.PC := Index (IR.Y);
      end Do_Jump;
      --
    begin
      case ND.IR.F is
        when k_Store =>  --  [T-1].all := [T], then pop 2x.
          if Typ_with_Variant_Part (Typen'Val (IR.Y))
            and then Typen'Val (IR.Y) /= ND.S (Curr_TCB.T).Special
          then
            raise VM_Invalid_Data;  --  Source contains uninitialized data.
          end if;
          --  NB: we don't check the destination discriminant
          --  which may be wrong for the right reason, i.e. on first
          --  assignment to a variable, which has contained garbage
          --  before the assignment.
          ND.S (Index (ND.S (Curr_TCB.T - 1).I)) := ND.S (Curr_TCB.T);
          Pop (2);
        when k_Store_Discrete =>  --  [T-1].all := [T], then pop 2x.
          ND.S (Index (ND.S (Curr_TCB.T - 1).I)).I := ND.S (Curr_TCB.T).I;
          Pop (2);
        when k_Store_Discrete_Literal =>  --  [T].all := IR.Y, then pop.
          --  Equivalent to: Push_Discrete_Literal, then Store_Discrete.
          --  No validity check: the value is discrete.
          --  Range-checked at compile-time (in current version of HAC
          --  where all ranges & subtypes are static).
          --  Future versions: possible range checks would be between
          --  k_Push_Discrete_Literal and k_Store; then, no folding
          --  into k_Store_Discrete_Literal.
          ND.S (Index (ND.S (Curr_TCB.T).I)).I := IR.Y;
          Pop;
        when k_Store_Float_Literal =>  --  [T].all := float_table (IR.Y), then pop.
          ND.S (Index (ND.S (Curr_TCB.T).I)) :=
            GR_Real (CD.Float_Constants_Table (Integer (IR.Y)));
          Pop;
        --
        when Atomic_Data_Push_Opcode  => Do_Atomic_Data_Push_Operation;
        when Literal_Push_Opcode      => Do_Literal_Push_Operation;
        when Composite_Data_Opcode    => Composite_Data.Do_Composite_Data_Operation (CD, ND);
        when Unary_Operator_Opcode    => Operators.Do_Unary_Operator (ND);
        when Binary_Operator_Opcode   => Operators.Do_Binary_Operator (ND);
        when Multiple_Operator_Opcode => Operators.Do_Multiple_Operator (ND);
        when Special_Operator_Opcode  => Operators.Do_Special_Operator (ND);
        when Multi_Statement_Opcode   => Multi_Statement.Do_Multi_Statement_Operation (CD, ND);
        when Calling_Opcode           => Calls.Do_Calling_Operation (CD, ND);
        when Tasking_Opcode           => Tasking.Do_Tasking_Operation (CD, ND);
        --
        when k_Jump =>
          Do_Jump;
        when k_Jump_If_Zero_With_Pop =>
          --  NB: this is the original conditional jump in Pascal-S.
          if ND.S (Curr_TCB.T).I = 0 then
            Do_Jump;
          end if;
          Pop;  --  NB: the popping happens regardless of the branch.
        when k_Jump_If_Zero_No_Pop =>
          if ND.S (Curr_TCB.T).I = 0 then
            Do_Jump;
          end if;
        when k_Jump_If_Non_Zero_No_Pop =>
          if ND.S (Curr_TCB.T).I /= 0 then
            Do_Jump;
          end if;
        --
        when k_Check_Lower_Bound => Check_Lower (IR.X, Typen'Val (IR.Y), Index (IR.Z));
        when k_Check_Upper_Bound => Check_Upper (IR.X, Typen'Val (IR.Y), Index (IR.Z));
        --
        when k_Variable_Initialization => Do_Code_for_Automatic_Initialization;
        when k_HAT_Procedure           => Do_HAT_Procedure;
        when k_HAT_Function            => Do_HAT_Function;
        --
        when k_Pop =>
          Pop;
        when k_Swap =>
          Do_Swap;
        when k_Pop_to_Temp =>
          Curr_TCB.R_Temp := ND.S (Curr_TCB.T);
          Pop;
        when k_Push_Temp =>
          Push;
          ND.S (Curr_TCB.T) := Curr_TCB.R_Temp;
        when k_Push_Two_Discrete_Literals =>
          Push (2);
          ND.S (Curr_TCB.T - 1).I := IR.X;
          ND.S (Curr_TCB.T).I     := IR.Y;
        when k_Push_Two_Float_Literals =>
          Push (2);
          ND.S (Curr_TCB.T - 1) := GR_Real (CD.Float_Constants_Table (Integer (IR.X)));
          ND.S (Curr_TCB.T)     := GR_Real (CD.Float_Constants_Table (Integer (IR.Y)));
      end case;
    exception
      when others =>
        Add_Stack_Trace_Line (Offset => 0);
        ND.PS := Exception_Raised;
        raise;
    end Execute_Current_Instruction;

    procedure Execute_Current_Instruction_with_Exception with Inline is
      use Ada.Exceptions;
    begin
      Execute_Current_Instruction;
      if ND.PS = Exception_Raised then
        --  We have just executed a Return, so the last instruction
        --  (with the program counter back to the caller side), was a Call.
        Add_Stack_Trace_Line (Offset => 1);
      end if;
    exception
      when VM_Case_Check_Error =>
        Raise_Standard (ND, VME_Program_Error, "CASE Statement doesn't cover all cases");
      when VM_Constraint_Error =>
        Raise_Standard (ND, VME_Constraint_Error);
      when VM_Subprogram_Spec =>
        Raise_Standard (ND, VME_Program_Error, "(HAC bug) Unlinked subprogram specification");
      when E : VM_Division_by_0 =>
        Raise_Standard (ND, VME_Constraint_Error, "Division by 0 (operator: " & Exception_Message (E) & ')');
      when VM_End_Error =>
        Raise_Standard (ND, VME_End_Error, "");
      when VM_Function_End_without_Return =>
        Raise_Standard (ND, VME_Program_Error, "Function's end reached without ""return"" statement");
      when VM_Invalid_Data =>
        Raise_Standard (ND, VME_Constraint_Error, "Invalid data (maybe due to an uninitialized variable)");
      when E : VM_Out_of_Range  =>
        Raise_Standard (ND, VME_Constraint_Error, "Out of range" & Exception_Message (E));
      when VM_Overflow_Error =>
        Raise_Standard (ND, VME_Constraint_Error, "Overflow check failed");
      when VM_Stack_Overflow  =>
        Raise_Standard (ND, VME_Storage_Error, "Stack overflow");
      when VM_Stack_Underflow =>
        Raise_Standard (ND, VME_Storage_Error, "Stack underflow");
      when VM_Raised_Exception =>
        null;  --  HAC exception has been already raised (see Name_Error for an example).
    end Execute_Current_Instruction_with_Exception;

    procedure Single_Task_Delays is
      User_Aborted : Boolean;
      use Ada.Calendar, Tasking;
      wake : constant Time := ND.TCB (ND.CurTask).WAKETIME;
    begin
      ND.SYSCLOCK := Clock;
      if wake > ND.SYSCLOCK then
        while wake - ND.SYSCLOCK > TSlice loop
          Feedback
            (Stack_Current => ND.TCB (ND.CurTask).T,
             Stack_Total   => ND.S'Last,
             Wall_Clock    => ND.SYSCLOCK,
             User_Abort    => User_Aborted);
          --
          if User_Aborted then
            Raise_Standard (ND, VME_User_Abort, "");
          end if;
          delay TSlice;
          ND.SYSCLOCK := Clock;
        end loop;
        delay Duration'Max (0.0, wake - ND.SYSCLOCK);
      end if;
      ND.SWITCH := False;
      ND.Single_Task_Delay_Pending := False;
    end Single_Task_Delays;

    User_Aborted : Boolean;

  begin  --  Interpret
    Start_Interpreter;
    --
    Running_State :
    loop  --  ... until Processor state is not Running or Exception_Raised
      if ND.Scheduler = Single_Task then
        if ND.Single_Task_Delay_Pending then
          Single_Task_Delays;
        end if;
      else
        Tasking.Manage_Scheduling (CD, ND);
      end if;
      if ND.feedback_tick = 0 then
        ND.SYSCLOCK := Ada.Calendar.Clock;
        Feedback
          (Stack_Current => ND.TCB (ND.CurTask).T,
           Stack_Total   => ND.S'Last,
           Wall_Clock    => ND.SYSCLOCK,
           User_Abort    => User_Aborted);
        --
        if User_Aborted then
          Raise_Standard (ND, VME_User_Abort, "");
        end if;
      end if;
      ND.feedback_tick := ND.feedback_tick + 1;
      exit Running_State when ND.PS = DEADLOCK or ND.PS = FIN;  --  SmallAda inter.pas line 490
      --
      Fetch_Instruction;
      --  HERE IS THE POINT WHERE THE TASK MONITORING IS CALLED (removed)
      Execute_Current_Instruction_with_Exception;
      Post_Mortem.Max_Stack_Usage := Integer'Max (Post_Mortem.Max_Stack_Usage, ND.TCB (ND.CurTask).T);
      --
      exit Running_State when ND.PS not in Running_or_in_Exception;
    end loop Running_State;
    --
    if ND.PS not in Exception_Raised .. FIN then
      Post_Mortem_Dump (CD, ND);
    end if;
    --
    Free_Allocated_Contents (ND, Post_Mortem.Open_Files);
    --
    Post_Mortem.Unhandled  := ND.TCB (ND.CurTask).Exception_Info;
    Post_Mortem.Stack_Size := In_Defs.Stack_Type'Last;
    --  Use Is_Exception_Raised to check whether an exception was
    --  unhandled when leaving the interpreter.
    case ND.PS is
      when FIN              => null;  --  All good, end reached (can have an unhandled exception).
      when Running          => null;  --  Should not happen here.
      when Exception_Raised => null;  --  Unhandled exception information stored in Unhandled.
      when DEADLOCK         => raise Abnormal_Termination with "Tasking: Deadlock";
      when WAIT             => raise Abnormal_Termination with "Tasking: Wait";
    end case;
  end Interpret;

  function Current_IO_Get_Needs_Skip_Line return Boolean is
  begin
    return True;  --  The input is buffered with Ada.Text_IO.Get (not Get_Immediate).
  end Current_IO_Get_Needs_Skip_Line;

  procedure Interpret_on_Current_IO (
    BD_CIO           : in out Builder.Build_Data;  --  Everything is compiled and ready to run
    Argument_Shift   : in     Natural := 0;   --  Number of arguments to be skipped
    Full_Script_Name : in     String;         --  This is for Command_Name
    Post_Mortem      :    out Post_Mortem_Data
  )
  is

    procedure No_Feedback (
      Stack_Current, Stack_Total : in     Natural;
      Wall_Clock                 : in     Ada.Calendar.Time;
      User_Abort                 :    out Boolean
    )
    is
    pragma Unreferenced (Stack_Total, Wall_Clock, Stack_Current);
    begin
      User_Abort := False;  --  Ctrl-C will make it - in a less polite way...
    end No_Feedback;

    function Shifted_Argument_Count return Natural is
    begin
      return Ada.Command_Line.Argument_Count - Argument_Shift;
    end Shifted_Argument_Count;

    function Shifted_Argument (Number : Positive) return String is
    begin
      return Ada.Command_Line.Argument (Number + Argument_Shift);
    end Shifted_Argument;

    function Custom_Command_Name return String is
    begin
      return Full_Script_Name;
    end Custom_Command_Name;

    package Current_IO_Console is new
      Console_Traits
         (Ada.Text_IO.End_Of_File,
          Ada.Text_IO.End_Of_Line,
          Current_IO_Get_Needs_Skip_Line,
          Defs.IIO.Get,
          Defs.RIO.Get,
          Ada.Text_IO.Get,
          Ada.Text_IO.Get_Immediate,
          Ada.Text_IO.Get_Line,
          Ada.Text_IO.Skip_Line,
          Defs.IIO.Put,
          Defs.RIO.Put,
          Defs.BIO.Put,
          HAT.Put,
          HAT.Put,
          Ada.Text_IO.New_Line
         );

    package Custom_System_Calls is new
      System_Calls_Traits
         (Shifted_Argument_Count,
          Shifted_Argument,
          Custom_Command_Name,
          HAT.Shell_Execute,
          HAT.Shell_Execute,  --  This profile has an Output parameter.
          HAT.Directory_Separator
         );

    procedure Interpret_on_Current_IO_Instance is new
      Interpret
         (No_Feedback,
          Current_IO_Console,
          Custom_System_Calls
         );

  begin
    Interpret_on_Current_IO_Instance (BD_CIO, Post_Mortem);
  end Interpret_on_Current_IO;

  function Image (E : Exception_Propagation_Data) return String is
    Img : constant String := Exception_Type'Image (E.Currently_Raised.Ex_Typ);
  begin
    case E.Currently_Raised.Ex_Typ is
      when No_Exception =>
        return "";
      when VME_User_Abort =>
        return "User_Abort";
      when VME_Custom =>
        return "(custom)";  --  needs to use details
      when Ada_Error_Exception_Type =>
        --  Turn the enumerated item identifier, e.g. VME_MODE_ERROR, to "Mode_Error":
        return Img (Img'First + 4) &
          Ada.Characters.Handling.To_Lower (Img (Img'First + 5 .. Img'Last - 6)) &
          "_Error";
    end case;
  end Image;

  function Message (E : Exception_Propagation_Data) return String is
  begin
    return HAT.To_String (E.Exception_Message);
  end Message;

  function Is_Exception_Raised (E : Exception_Propagation_Data) return Boolean is
  begin
    return E.Currently_Raised.Ex_Typ /= No_Exception;
  end Is_Exception_Raised;

  function Is_User_Abort (E : Exception_Propagation_Data) return Boolean is
  begin
    return E.Currently_Raised.Ex_Typ = VME_User_Abort;
  end Is_User_Abort;

  procedure Show_Trace_Back (E : Exception_Propagation_Data) is
  begin
    for STL of E.ST_Message loop
      Show_Line_Information (
        HAT.To_String (STL.File_Name),
        HAT.To_String (STL.Full_Block_Id),
        STL.Line_Number
      );
    end loop;
  end Show_Trace_Back;

end HAC_Sys.PCode.Interpreter;
