-------------------------------------------------------------------------------------
--
--  HAC - HAC Ada Compiler
--
--  A compiler in Ada for an Ada subset
--
--  Copyright, license, etc. : see top package.
--
-------------------------------------------------------------------------------------
--

package HAC_Sys.Parser.Helpers is

  use Co_Defs, Defs;

  ----------------------
  --  Symbol testing  --
  ----------------------

  --  If needed symbol S is correct, consume it;
  --  otherwise output error code E.
  --
  --  Optionally, we consume a symbol Forgive that
  --  the programmer may have written instead of S.
  --  For instance '[' instead of '('.
  --
  procedure Need
    (CD      : in out Compiler_Data;
     S       :        Symbol;
     E       :        Compile_Diagnostic;
     Forgive :        Symbol := Dummy_Symbol);

  --  Issue error N, then skip all subsequent symbols
  --  that are not in the FSys set.
  --
  procedure Error_then_Skip
    (CD   : in out Compiler_Data;
     FSys :        Symset;
     N    :        Compile_Diagnostic;
     hint :        String := "");

  --  Issue error N, then skip all subsequent symbols
  --  that are not equal to S.
  --
  procedure Error_then_Skip
    (CD   : in out Compiler_Data;
     S    :        Symbol;
     N    :        Compile_Diagnostic;
     hint :        String := "");

  --  Test if current symbol is in the S1 set, otherwise
  --  issue error N. If stop_on_error = False, we skip
  --  subsequent symbols that are not in the union (S1 + S2).
  --
  procedure Test
    (CD            : in out Compiler_Data;
     S1, S2        :        Symset;
     N             :        Compile_Diagnostic;
     stop_on_error :        Boolean := False);

  procedure Need_Semicolon_after_Declaration (CD : in out Compiler_Data; FSys : Symset);

  procedure Need_END_Symbol (CD : in out Compiler_Data);

  procedure Ignore_Extra_Semicolons (CD : in out Compiler_Data);

  procedure Need_Semicolon (CD : in out Compiler_Data);

  -----------------------------------
  --  Data type checks and errors  --
  -----------------------------------

  procedure Check_Boolean (CD : in out Compiler_Data; T : Typen);

  procedure Check_Integer (CD : in out Compiler_Data; T : Typen);

  procedure Argument_Type_Not_Supported (CD : in out Compiler_Data);

  function Nice_Exact_Image (CD : Compiler_Data; xT : Exact_Typ'Class) return String;

  procedure Type_Mismatch
    (CD               : in out Compiler_Data;
     Err              :        Compile_Diagnostic;
     Found, Expected  :        Exact_Typ'Class);

  procedure Type_Mismatch
    (CD       : in out Compiler_Data;
     Err      :        Compile_Diagnostic;
     Found    :        Exact_Subtyp;
     Expected :        Typen);

  procedure Type_Mismatch
    (CD       : in out Compiler_Data;
     Err      :        Compile_Diagnostic;
     Found    :        Exact_Subtyp;
     Expected :        Typ_Set);

  function Op_Hint (OP : Symbol) return String;

  procedure Issue_Undefined_Operator_Error  --  Unary
    (CD       : in out Compiler_Data;
     Operator :        Symbol;
     Right    :        Exact_Subtyp);

  procedure Issue_Undefined_Operator_Error  --  Binary
    (CD          : in out Compiler_Data;
     Operator    :        Symbol;
     Left, Right :        Exact_Subtyp);

  --  https://en.wikipedia.org/wiki/Type_conversion#Implicit_type_conversion
  --  One of the most useful feature of Ada is the absence of type coercion.
  --  Note from the Python 2.5 doc:
  --  "In Python 3.0, coercion will not be supported."
  --
  procedure Forbid_Type_Coercion
    (CD          : in out Compiler_Data;
     Operator    :        Symbol;
     Left, Right :        Exact_Subtyp);

  procedure Forbid_Type_Coercion
    (CD              : in out Compiler_Data;
     Found, Expected :        Exact_Subtyp);

  ------------------------------------
  --  Symbol sets used for parsing  --
  ------------------------------------

  --  Singletons:

  function Singleton (s : Symbol) return Symset;

  --  Specific singletons:

  Becomes_Set   : constant Symset := (Becomes    => True, others => False);
  Colon_Set     : constant Symset := (Colon      => True, others => False);
  END_Set       : constant Symset := (END_Symbol => True, others => False);
  IDent_Set     : constant Symset := (IDent      => True, others => False);
  RParent_Set   : constant Symset := (RParent    => True, others => False);
  Semicolon_Set : constant Symset := (Semicolon  => True, others => False);

  --  Specific sets:

  Alt_Finger_THEN : constant Symset :=
    --  For "WHEN" in CASE statements ("THEN" is wrong,
    --  but that error is processed specifically).
    (Alt | Finger | THEN_Symbol => True, others => False);

  Becomes_Comma_IDent_Semicolon : constant Symset :=
    (Semicolon | Comma | IDent | Becomes => True, others => False);

  Becomes_EQL_Semicolon : constant Symset :=
    (Becomes | EQL | Semicolon => True, others => False);

  Becomes_EQL : constant Symset :=
    (Becomes | EQL => True, others => False);

  Colon_Comma_LParent_RParent_Semicolon : constant Symset :=
    (Colon | Comma | LParent | RParent | Semicolon => True, others => False);

  Colon_Comma_RParent : constant Symset :=
    (Colon | Comma | RParent => True, others => False);

  Colon_Comma_IS_OF : constant Symset :=
    (Colon | Comma | IS_Symbol | OF_Symbol => True, others => False);

  Comma_END_IDent_Semicolon : constant Symset :=
    (Comma | END_Symbol | IDent | Semicolon => True, others => False);

  Comma_IDent_Semicolon : constant Symset :=
    (Comma | IDent | Semicolon => True, others => False);

  Comma_IDent_RParent_Semicolon : constant Symset :=
    (Comma | IDent | RParent | Semicolon => True, others => False);

  Comma_OF_RParent : constant Symset :=
    (Comma | RParent | OF_Symbol => True, others => False);

  Comma_RParent : constant Symset :=
    (Comma | RParent => True, others => False);

  DO_LOOP : constant Symset :=
    (DO_Symbol | LOOP_Symbol => True, others => False);

  DO_THEN : constant Symset :=
    (DO_Symbol | THEN_Symbol => True, others => False);

  ELSE_ELSIF_END : constant Symset :=
    (ELSE_Symbol | ELSIF_Symbol | END_Symbol => True, others => False);

  ELSE_END_OR : constant Symset :=
    (ELSE_Symbol | END_Symbol | OR_Symbol => True, others => False);

  ELSE_OR : constant Symset :=
    (ELSE_Symbol | OR_Symbol => True, others => False);

  END_IDent_Semicolon : constant Symset :=
    (END_Symbol | IDent | Semicolon => True, others => False);

  END_LOOP_RANGE_Double_Dot : constant Symset :=
    (END_Symbol | LOOP_Symbol | Range_Double_Dot_Symbol => True, others => False);

  END_LOOP_Semicolon : constant Symset :=
    (END_Symbol | LOOP_Symbol | Semicolon => True, others => False);

  END_WHEN : constant Symset :=
    (END_Symbol | WHEN_Symbol => True, others => False);

  OF_RANGE_Double_Dot_RParent : constant Symset :=
    (OF_Symbol | Range_Double_Dot_Symbol | RParent => True, others => False);

  --  Other sets, named by their context:

  After_Subprogram_Parameters : constant Symset :=
    (IS_Symbol | RETURN_Symbol | Semicolon | WITH_Symbol => True, others => False);

  Block_Begin_Symbol : constant Symset :=
   (PROCEDURE_Symbol |
    FUNCTION_Symbol  |
    TASK_Symbol      |
    ENTRY_Symbol     |
    BEGIN_Symbol     |
    DECLARE_Symbol   => True,
    others           => False);

  Constant_Definition_Begin_Symbol : constant Symset :=
   (Plus              |
    Minus             |
    integer_literal   |
    real_literal      |
    character_literal |
    IDent             => True,
    others            => False);

  Declaration_X_Subprogram_Symbol : constant Symset :=
    (IDent          |
     PACKAGE_Symbol |
     SUBTYPE_Symbol |
     TYPE_Symbol    |
     TASK_Symbol    |
     USE_Symbol     => True,
     others         => False);

  Declaration_Symbol : constant Symset :=
    Declaration_X_Subprogram_Symbol +
    (PROCEDURE_Symbol |
     FUNCTION_Symbol  => True,
     others           => False);

  Primary_Begin_Symbol : constant Symset :=
   (integer_literal   |
    real_literal      |
    character_literal |
    string_literal    |
    IDent             |
    LParent           => True,
    others            => False);

  Fail_after_FOR : constant Symset :=
    (IN_Symbol               |
     Range_Double_Dot_Symbol |
     LOOP_Symbol             |
     END_Symbol              => True,
     others                  => False);

  Plus_Minus_Set : constant Symset :=
    (Plus_Minus => True, others => False);

  Selector_Symbol : constant Symset :=
    (LParent | Period => True, others => False);

  Selector_Symbol_Loose : constant Symset :=
    (LBrack | LParent | Period => True, others => False);

  Statement_Begin_Symbol : constant Symset :=
   (IDent          |
    BEGIN_Symbol   |
    DECLARE_Symbol |
    IF_Symbol      |
    WHILE_Symbol   |
    LOOP_Symbol    |
    FOR_Symbol     |
    CASE_Symbol    |
    EXIT_Symbol    |
    NULL_Symbol    |
    RETURN_Symbol  |
    SELECT_Symbol  |
    ACCEPT_Symbol  |
    DELAY_Symbol   => True,
    others         => False);

  Symbols_after_Subprogram_Identifier : constant Symset :=
    (LParent | RETURN_Symbol | IS_Symbol | Semicolon |
     WITH_Symbol  --  Aspect
     => True,
     others => False);

  Type_Begin_Symbol : constant Symset :=
   (ABSTRACT_Symbol | ACCESS_Symbol | ARRAY_Symbol |
    DIGITS_Symbol | DELTA_Symbol |
    INTERFACE_Symbol | LIMITED_Symbol |
    NOT_Symbol |  --  For "not null" (null_exclusion)
    NEW_Symbol |
    PRIVATE_Symbol | PROTECTED_Symbol |
    RANGE_Keyword_Symbol | RECORD_Symbol |
    SYNCHRONIZED_Symbol |
    TASK_Symbol | TAGGED_Symbol |
    LParent        => True,
    others         => False);

  Subtype_Begin_Symbol : constant Symset :=
   (IDent      |
    NOT_Symbol => True,  --  For "not null" (null_exclusion)
    others     => False);

  ------------------
  --  Types sets  --
  ------------------

  function Singleton (t : Typen) return Typ_Set with Inline;

  Numeric_Typ_Set  : constant Typ_Set := (Numeric_Typ           => True, others => False);
  Bools_Set        : constant Typ_Set := (Bools                 => True, others => False);
  Chars_Set        : constant Typ_Set := (Chars                 => True, others => False);
  Ints_Set         : constant Typ_Set := (Ints                  => True, others => False);
  Floats_Set       : constant Typ_Set := (Floats                => True, others => False);
  Arrays_Set       : constant Typ_Set := (Arrays                => True, others => False);
  VStrings_Set     : constant Typ_Set := (VStrings              => True, others => False);
  Times_Set        : constant Typ_Set := (Times                 => True, others => False);
  Durations_Set    : constant Typ_Set := (Durations             => True, others => False);
  Text_Files_Set   : constant Typ_Set := (Text_Files            => True, others => False);
  Dir_Entry_Set    : constant Typ_Set := (Directory_Entry_Types => True, others => False);
  Str_Lit_Set      : constant Typ_Set := (String_Literals       => True, others => False);
  Str_as_VStr_Set  : constant Typ_Set := (Strings_as_VStrings   => True, others => False);

  Standard_Set                : constant Typ_Set := (Standard_Typ => True, others => False);
  PCode_Atomic_Comparable_Typ : constant Typ_Set := Discrete_Typ or Numeric_Typ_Set or VStrings_Set;
  PCode_Atomic_Nonlimited_Typ : constant Typ_Set := (Standard_Set or Discrete_Typ) and not Text_Files_Set;
  Text_IO_Get_Item_Set        : constant Typ_Set := (Standard_Set and not Bools_Set) or Arrays_Set;

  --  RM 3.2 (3):
  Scalar_Set : constant Typ_Set :=
    (Ints | Floats | Durations | Chars | Bools | Enums => True, others => False);

  Internally_VString_Set : constant Typ_Set := VStrings_Set or Str_as_VStr_Set;

  ------------------
  --  Base types  --
  ------------------

  Standard_Integer : constant Exact_Subtyp := (Ints, 0, False, HAC_Integer'First, HAC_Integer'Last);

  -------------
  --  Misc.  --
  -------------

  --  Check if we have an "array of Character", for instance a String.
  --
  function Is_Char_Array (CD : Compiler_Data; T : Exact_Subtyp) return Boolean;

  --  Convert a string of any kind sitting on stack top to VString.
  procedure Check_any_String_and_promote_to_VString
    (CD : in out Compiler_Data; X : in out Exact_Subtyp; include_characters : Boolean);

  ------------------------------------------------------------------
  ------------------------------------------------Locate_Identifier-
  --
  --   - Aliases are resolved (True -> Standard.True).
  --   - Parsing continues on each "package_name.": e.g. on "Pkg.",
  --       parser will parse "Pkg.Child_Pkg.Sub_pkg.Var.X" until the
  --       non-package entity: "Var".
  --
  function Locate_Identifier
    (CD               : in out Compiler_Data;
     Id               : in     Alfa;
     Level            : in     Defs.Nesting_Level;
     Fail_when_No_Id  : in     Boolean := True;
     Alias_Resolution : in     Boolean := True;
     Level_0_Filter   : in     Boolean := True;
     Public_Filter    : in     Index   := Index'Last)
  return Natural;

  function Locate_CD_Id
    (CD               : in out Compiler_Data;
     Level            : in     Defs.Nesting_Level;
     Fail_when_No_Id  : in     Boolean := True;
     Alias_Resolution : in     Boolean := True;
     Level_0_Filter   : in     Boolean := True;
     Public_Filter    : in     Index   := Index'Last)
  return Natural;

  procedure Check_Duplicate_Specification
    (CD         : in out Compiler_Data;
     old_id_idx :        Natural;
     id_current :        Alfa);

  procedure Check_Subprogram_Spec_Body_Consistency
    (CD         : in out Compiler_Data;
     old_id_idx :        Natural;
     new_id_idx :        Natural;
     id_current :        Alfa);

  procedure Link_Forward_Declaration
    (CD         : in out Compiler_Data;
     old_id_idx :        Positive;
     new_id_idx :        Positive);

  procedure Check_Incomplete_Definitions
    (CD    : in out Co_Defs.Compiler_Data;
     level :        Defs.Nesting_Level);

  --  Check initialization of a variable or parameter
  --  when read in an expression.
  --
  procedure Mark_Read_and_Check_Read_before_Written
    (CD      : in out Compiler_Data;
     context : in     Flow_Context;
     item    : in out Identifier_Table_Entry);

  --  Check usage of variables and parameters
  --  after the last statement.
  --
  procedure Check_Unused_or_Uninitialized_Items
    (CD    : in out Compiler_Data;
     level : in     Defs.Nesting_Level);

  function Number_of_Parameters
    (CD         : in out Compiler_Data;
     id_idx     : in     Natural)
  return Natural;

  --  Search a record type's own field list (scoped to that record's block,
  --  not the general identifier scope) for a field named Field_Name.
  --  Returns the field's id_table index, or No_Id if there is no such field.
  --
  function Locate_Record_Field
    (CD         : in out Compiler_Data;
     Record_Ref : in     Index;
     Field_Name : in     Alfa)
  return Integer;

  --  Given a destination's expected type and the type of a value already
  --  produced on the stack (Found_Typ, from an Expression or from
  --  Aggregates), do the full assignment-compatibility check (range checks,
  --  type coercion rules, string/VString special cases) and emit either
  --  k_Store (scalar/enum) or k_Copy_Block (composite). This is exactly the
  --  tail of plain assignment (Statements.Assignment), factored out here so
  --  that Aggregates can reuse it, without creating a circular dependency
  --  between Statements and Aggregates.
  --
  procedure Emit_Type_Checked_Store_or_Copy
    (CD           : in out Compiler_Data;
     Expected_Typ : in     Exact_Subtyp;
     Found_Typ    : in     Exact_Subtyp);

end HAC_Sys.Parser.Helpers;
