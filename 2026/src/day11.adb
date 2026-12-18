with Ada.Containers.Vectors;
with Ada.Strings.Fixed;
with Ada.Strings.Maps;
with Ada.Text_IO; use Ada.Text_IO;
with Integer_Intervals;
with Interfaces; use Interfaces;

procedure Day11 is
   type Register_Value is new Integer_64;

   type Instruction_Kind is (Add, Sub);
   type Conditional_Kind is (None, Less, Greater);
   type Instruction is record
      Kind : Instruction_Kind;
      Condition : Conditional_Kind;
      Argument, Comparator : Register_Value;
   end record;

   function Acc_Sign (Instr : Instruction) return Register_Value is
      (case Instr.Kind is
         when Add => 1,
         when Sub => -1)
      with Inline;

   function Apply (Instr : Instruction; Acc : Register_Value)
      return Register_Value is (Instr.Argument + Acc_Sign (Instr) * Acc)
      with Inline;

   function Matches (Instr : Instruction; Acc : Register_Value)
      return Boolean is (case Instr.Condition is
         when None => True,
         when Less => Acc < Instr.Comparator,
         when Greater => Acc > Instr.Comparator);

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
   begin
      for Instr of Program loop
         if Matches (Instr, Acc) then
            Acc := Apply (Instr, Acc);
         end if;
      end loop;
      return Acc;
   end Part_1;

   type Count_Type is new Integer_64 range 0 .. Integer_64'Last;
   function Part_2 return Count_Type is
      package Intervals is new Integer_Intervals
         (Element_Type => Register_Value);
      use Intervals;

      type Counted_Interval is record
         Ival : Interval;
         Count : Count_Type;
      end record;

      --  Invariant: Elements are ordered and non-overlapping
      --  TODO: Store Closed_Intervals instead of more easily maintain
      --  invariants
      package Interval_Count_Maps is new Ada.Containers.Vectors
         (Index_Type => Positive,
          Element_Type => Counted_Interval);
      subtype Interval_Count_Map is Interval_Count_Maps.Vector;
      function Has_Element (Position : Interval_Count_Maps.Cursor)
         return Boolean
         renames Interval_Count_Maps.Has_Element;
      function Next (Position : Interval_Count_Maps.Cursor)
         return Interval_Count_Maps.Cursor
         renames Interval_Count_Maps.Next;
      function Element (Position : Interval_Count_Maps.Cursor)
         return Counted_Interval
         renames Interval_Count_Maps.Element;

      Accumulator_Counts : Interval_Count_Map :=
         [(Ival => Full_Interval, Count => 1)];
      Included_Counts, Excluded_Counts : Interval_Count_Map;
   begin
      for Instr of Program loop
         Included_Counts.Clear;
         Excluded_Counts.Clear;

         --  Split at condition
         case Instr.Condition is
            when None =>
               Included_Counts.Assign (Accumulator_Counts);
            when Less =>
               declare
                  I : Interval_Count_Maps.Cursor := Accumulator_Counts.First;
                  Inside, Outside : Interval;
               begin
                  --  TODO: Binary search for split point
                  while Interval_Count_Maps.Has_Element (I) and then
                     Is_Before (Element (I).Ival, Instr.Comparator)
                  loop
                     Included_Counts.Append (Element (I));
                     I := Next (I);
                  end loop;
                  if Interval_Count_Maps.Has_Element (I) then
                     Split (Base => Element (I).Ival,
                            Point => Instr.Comparator,
                            Test => Include_After,
                            Before => Inside, After => Outside);
                     if not Is_Empty (Inside) then
                        Included_Counts.Append
                           (Counted_Interval'(Inside, Element (I).Count));
                     end if;
                     if not Is_Empty (Outside) then
                        Excluded_Counts.Append
                           (Counted_Interval'(Outside, Element (I).Count));
                     end if;
                     I := Next (I);
                  end if;
                  while Interval_Count_Maps.Has_Element (I) loop
                     Excluded_Counts.Append (Element (I));
                     I := Next (I);
                  end loop;
               end;
            when Greater =>
               declare
                  I : Interval_Count_Maps.Cursor := Accumulator_Counts.First;
                  Inside, Outside : Interval;
               begin
                  --  TODO: Binary search for split point
                  while Interval_Count_Maps.Has_Element (I) and then
                     Is_Before (Element (I).Ival, Instr.Comparator + 1)
                  loop
                     Excluded_Counts.Append (Element (I));
                     I := Next (I);
                  end loop;
                  if Interval_Count_Maps.Has_Element (I) then
                     Split (Base => Element (I).Ival,
                            Point => Instr.Comparator,
                            Test => Include_Before,
                            Before => Outside, After => Inside);
                     if not Is_Empty (Outside) then
                        Excluded_Counts.Append
                           (Counted_Interval'(Outside, Element (I).Count));
                     end if;
                     if not Is_Empty (Inside) then
                        Included_Counts.Append
                           (Counted_Interval'(Inside, Element (I).Count));
                     end if;
                     I := Next (I);
                  end if;
                  while Interval_Count_Maps.Has_Element (I) loop
                     Included_Counts.Append (Element (I));
                     I := Next (I);
                  end loop;
               end;
         end case;

         --  Modify Included_Counts
         case Instr.Kind is
            when Add =>
               null;
            when Sub =>
               for V of Included_Counts loop
                  V.Ival := -V.Ival;
               end loop;
               Included_Counts.Reverse_Elements;
         end case;

         for V of Included_Counts loop
            V.Ival := V.Ival + Instr.Argument;
         end loop;

         --  Merge included+excluded
         Accumulator_Counts.Clear;
         declare
            Inc_Cur : Interval_Count_Maps.Cursor := Included_Counts.First;
            Exc_Cur : Interval_Count_Maps.Cursor := Excluded_Counts.First;
            Common, Before, After : Interval;
            Before_Cur : Interval_Count_Maps.Cursor;
         begin
            while Has_Element (Inc_Cur) and then Has_Element (Exc_Cur) loop
               --  TODO: Also merge with last element of Accumulator_Counts?
               Merge (Element (Inc_Cur).Ival,
                      Element (Exc_Cur).Ival,
                      Common => Common, Before => Before, After => After);
               if not Is_Empty (Before) then
                  if Contains (Element (Inc_Cur).Ival, Before) then
                     Before_Cur := Inc_Cur;
                  else
                     pragma Assert
                        (Contains (Element (Exc_Cur).Ival, Before));
                     Before_Cur := Exc_Cur;
                  end if;
                  Accumulator_Counts.Append
                     (Counted_Interval'(Before, Element (Before_Cur).Count));
               end if;
               if not Is_Empty (Common) then
                  Accumulator_Counts.Append
                     (Counted_Interval'(Common,
                        Element (Inc_Cur).Count + Element (Exc_Cur).Count));
               end if;

               if Contains (Element (Inc_Cur).Ival, After) then
                  Included_Counts (Inc_Cur).Ival := After;
               else
                  Inc_Cur := Next (Inc_Cur);
               end if;

               if Contains (Element (Exc_Cur).Ival, After) then
                  Excluded_Counts (Exc_Cur).Ival := After;
               else
                  Exc_Cur := Next (Exc_Cur);
               end if;
            end loop;

            while Has_Element (Inc_Cur) loop
               Accumulator_Counts.Append (Element (Inc_Cur));
               Inc_Cur := Next (Inc_Cur);
            end loop;
            while Has_Element (Exc_Cur) loop
               Accumulator_Counts.Append (Element (Exc_Cur));
               Exc_Cur := Next (Exc_Cur);
            end loop;
         end;
      end loop;

      for I of Accumulator_Counts loop
         if Contains (I.Ival, 2026) then
            return I.Count;
         end if;
      end loop;
      return 0;
   end Part_2;
begin
   Put_Line ("Part 1:" & Part_1'Image);
   Put_Line ("Part 2:" & Part_2'Image);
end Day11;
