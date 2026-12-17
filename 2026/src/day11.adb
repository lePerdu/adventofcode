with Ada.Containers.Vectors;
with Ada.Strings.Fixed;
with Ada.Strings.Maps;
with Ada.Text_IO; use Ada.Text_IO;
with Interfaces;

procedure Day11 is
   type Register_Value is new Interfaces.Integer_64;

   type Instruction_Kind is (Add, Sub);
   type Conditional_Kind is (None, Less, Greater);
   type Instruction is record
      Kind : Instruction_Kind;
      Condition: Conditional_Kind;
      Argument, Comparator : Register_Value;
   end record;

   Parse_Error : exception;
   function Parse_Instruction (Line : String) return Instruction is
      use Ada.Strings;
      use Ada.Strings.Fixed;
      use Ada.Strings.Maps;

      Instr : Instruction;
      Cursor : Natural := Line'First;

      procedure Skip_Whitespace is
      begin
         if Cursor /= 0 then
            Cursor := Index_Non_Blank (Line, Cursor);
         end if;
      end Skip_Whitespace;

      function Parse_Token return String is
         First : Positive;
         Last : Natural;
      begin
         Skip_Whitespace;
         if Cursor = 0 then
            return "";
         end if;
         Find_Token
            (Source => Line, Set => To_Set (Space),
             Test => Outside, From => Cursor,
             First => First, Last => Last);
         if Last = 0 then
            return "";
         end if;
         Cursor := (if Last = Line'Last then 0 else Last + 1);
         return Line (First .. Last);
      end Parse_Token;

      function Try_Token (Expected : String) return Boolean is
      begin
         declare
            Token : constant String := Parse_Token;
         begin
            return Token = Expected;
         end;
      end Try_Token;

      procedure Expect_Token (Expected : String) is
      begin
         if Parse_Token /= Expected then
            raise Parse_Error;
         end if;
      end Expect_Token;

      function Try_Parse_Number (Result : out Register_Value) return Boolean is
         First : Positive;
         Last : Natural;
      begin
         Skip_Whitespace;
         if Cursor = 0 then
            return False;
         end if;
         Find_Token
            (Source => Line, Set => To_Set (Space),
             Test => Outside, From => Cursor,
             First => First, Last => Last);
         if Last = 0 then
            return False;
         end if;
         begin
            Result := Register_Value'Value (Line (First .. Last));
         exception
            when Constraint_Error => return False;
            when others => raise;
         end;
         Cursor := (if Last = Line'Last then 0 else Last + 1);
         return True;
      end Try_Parse_Number;

      procedure Expect_Number (Result : out Register_Value) is
      begin
         if not Try_Parse_Number (Result) then
            raise Parse_Error;
         end if;
      end Expect_Number;

      procedure Expect_Eol is
      begin
         Skip_Whitespace;
         if Cursor /= 0 then
            raise Parse_Error with
               "expected EOF, got """ & Line (Cursor .. Line'Last) & """";
         end if;
      end Expect_Eol;
   begin
      Expect_Token ("acc");
      Expect_Token ("=");
      if Try_Parse_Number (Instr.Argument) then
         Expect_Token ("-");
         Expect_Token ("acc");
         Instr.Kind := Sub;
      else
         Expect_Token ("acc");
         Expect_Token ("+");
         Expect_Number (Instr.Argument);
         Instr.Kind := Add;
      end if;
      if Try_Token ("if") then
         Expect_Token ("acc");
         declare
            T : constant String := Parse_Token;
         begin
            if T = "<" then
               Instr.Condition := Less;
            elsif T = ">" then
               Instr.Condition := Greater;
            else
               raise Parse_Error;
            end if;
         end;
         Expect_Number (Instr.Comparator);
      else
         Instr.Condition := None;
         Instr.Comparator := 0;
      end if;
      Expect_Eol;
      return Instr;
   end Parse_Instruction;

   package Instruction_Vectors is new Ada.Containers.Vectors
      (Index_Type => Positive, Element_Type => Instruction);
   subtype Instruction_Vector is Instruction_Vectors.Vector;

   function Read_Input (File_Name : String) return Instruction_Vector is
      F : File_Type;
      Result : Instruction_Vector;
   begin
      Open (F, In_File, File_Name);
      while not End_Of_File (F) loop
         Result.Append (Parse_Instruction (Get_Line (F)));
      end loop;
      Close (F);
      return Result;
   end Read_Input;

   Program : constant Instruction_Vector :=
      Read_Input ("input/day11.txt");

   function Part_1 return Register_Value is
      Acc : Register_Value := 2026;

      Run_Instr : Boolean;
   begin
      for Instr of Program loop
         Run_Instr := (case Instr.Condition is
            when None => True,
            when Less => Acc < Instr.Comparator,
            when Greater => Acc > Instr.Comparator);
         if Run_Instr then
            Acc := (case Instr.Kind is
               when Add => Acc + Instr.Argument,
               when Sub => Instr.Argument - Acc);
         end if;
      end loop;
      return Acc;
   end Part_1;

   function Part_2 return Natural is (0);
begin
   Put_Line ("Part 1:" & Part_1'Image);
   Put_Line ("Part 2:" & Part_2'Image);
end Day11;
