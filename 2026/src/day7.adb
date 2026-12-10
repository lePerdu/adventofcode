with Ada.Containers.Indefinite_Vectors;
with Ada.Strings.Fixed;
with Ada.Strings.Maps.Constants;
with Ada.Text_IO; use Ada.Text_IO;
with Integer_Matrices;

procedure Day7 is
   --  TODO: Constrain type to upper case
   subtype Location_Name is String;
   type Location_ID is new Positive;

   type Coord is record
      Row, Col : Integer;
   end record;

   type Coord_Delta is record
      Row, Col : Integer;
   end record;

   function To_String (C : Coord) return String is
      (Ada.Strings.Fixed.Trim (C.Row'Image, Ada.Strings.Left)
       & "," &
       Ada.Strings.Fixed.Trim (C.Col'Image, Ada.Strings.Left));

   type Instruction_Kind is (Absolute, Relative, Between);
   type Instruction_Type (Kind : Instruction_Kind) is record
      Target_ID : Location_ID;
      case Kind is
         when Absolute => Position : Coord;
         when Relative =>
            Relative : Coord_Delta;
            From_ID : Location_ID;
         when Between => ID1, ID2 : Location_ID;
      end case;
   end record;

   package Instruction_Vectors is new Ada.Containers.Indefinite_Vectors
      (Index_Type => Positive, Element_Type => Instruction_Type);

   --  TODO: Use Hashed_Map?
   package Location_Tables is new Ada.Containers.Indefinite_Vectors
      (Index_Type => Location_ID, Element_Type => Location_Name);
   All_Locations : Location_Tables.Vector;

   function To_Location_ID (Name : Location_Name) return Location_ID is
   begin
      for ID in All_Locations.First_Index .. All_Locations.Last_Index loop
         if All_Locations (ID) = Name then
            return ID;
         end if;
      end loop;
      All_Locations.Append (Name);
      return All_Locations.Last_Index;
   end To_Location_ID;

   Parse_Error : exception;
   function Parse_Line (Line : String) return Instruction_Type is
      Location_Name_Set : Ada.Strings.Maps.Character_Set renames
         Ada.Strings.Maps.Constants.Upper_Set;

      Target_ID : Location_ID;

      First : Positive;
      Last : Natural;
      Cursor : Natural;
   begin
      Ada.Strings.Fixed.Find_Token
         (Source => Line, Set => Location_Name_Set,
          From => Line'First, Test => Ada.Strings.Inside,
          First => First, Last => Last);
      if Last = 0 then
         raise Parse_Error;
      end if;
      Target_ID := To_Location_ID (Line (First .. Last));

      Cursor := Ada.Strings.Fixed.Index (Line, "is at");
      if Cursor > 0 then
         declare
            Row_Cursor : constant Positive := Cursor + String'("is at")'Length;
            Comma_Cursor : constant Natural :=
               Ada.Strings.Fixed.Index (Line, ",", Row_Cursor);
            Col_Cursor : constant Positive := Comma_Cursor + 1;
            Instr : Instruction_Type (Absolute);
         begin
            if Comma_Cursor = 0 then
               raise Parse_Error;
            end if;
            Instr.Target_ID := Target_ID;
            Instr.Position.Row :=
               Integer'Value (Line (Row_Cursor .. Comma_Cursor - 1));
            Instr.Position.Col :=
               Integer'Value (Line (Col_Cursor .. Line'Last));
            return Instr;
         end;
      end if;
      Cursor := Ada.Strings.Fixed.Index (Line, "is between");
      if Cursor > 0 then
         declare
            Name_1_Cursor : constant Positive :=
               Cursor + String'("is between")'Length;
            And_Cursor : constant Natural :=
               Ada.Strings.Fixed.Index (Line, "and", Name_1_Cursor);
            Name_2_Cursor : constant Positive :=
               And_Cursor + String'("and")'Length;

            Instr : Instruction_Type (Between);
         begin
            if And_Cursor = 0 then
               raise Parse_Error;
            end if;
            Instr.Target_ID := Target_ID;
            Ada.Strings.Fixed.Find_Token
               (Source => Line, Set => Location_Name_Set,
                From => Name_1_Cursor, Test => Ada.Strings.Inside,
                First => First, Last => Last);
            Instr.ID1 := To_Location_ID (Line (First .. Last));

            Ada.Strings.Fixed.Find_Token
               (Source => Line, Set => Location_Name_Set,
               From => Name_2_Cursor, Test => Ada.Strings.Inside,
               First => First, Last => Last);
            Instr.ID2 := To_Location_ID (Line (First .. Last));

            return Instr;
         end;
      end if;
      Cursor := Ada.Strings.Fixed.Index (Line, "is");
      if Cursor > 0 then
         declare
            Row_Cursor : constant Positive := Cursor + String'("is")'Length;
            Comma_Cursor : constant Natural :=
               Ada.Strings.Fixed.Index (Line, ",", Row_Cursor);
            Col_Cursor : constant Positive := Comma_Cursor + 1;
            From_Cursor : constant Natural :=
               Ada.Strings.Fixed.Index (Line, "from", Comma_Cursor);
            Name_Cursor : constant Positive :=
               From_Cursor + String'("from")'Length;

            Instr : Instruction_Type (Relative);
         begin
            if Comma_Cursor = 0 or else From_Cursor = 0 then
               raise Parse_Error;
            end if;
            Instr.Target_ID := Target_ID;
            Instr.Relative.Row :=
               Integer'Value (Line (Row_Cursor .. Comma_Cursor - 1));
            Instr.Relative.Col :=
               Integer'Value (Line (Col_Cursor .. From_Cursor - 1));

            Ada.Strings.Fixed.Find_Token
               (Source => Line, Set => Location_Name_Set,
               From => Name_Cursor, Test => Ada.Strings.Inside,
               First => First, Last => Last);
            Instr.From_ID := To_Location_ID (Line (First .. Last));

            return Instr;
         end;
      end if;

      raise Parse_Error;
   end Parse_Line;

   function Read_Input (File_Name : String) return Instruction_Vectors.Vector
   is
      F : File_Type;
      Result : Instruction_Vectors.Vector;
   begin
      Open (F, In_File, File_Name);
      while not End_Of_File (F) loop
         Result.Append (Parse_Line (Get_Line (F)));
      end loop;
      Close (F);
      return Result;
   end Read_Input;

   All_Instructions : constant Instruction_Vectors.Vector :=
      Read_Input ("input/day7.txt");

   Shovel_ID : constant Location_ID := To_Location_ID ("SHOVEL");
   X_ID      : constant Location_ID := To_Location_ID ("X");
   Last_ID   : constant Location_ID := Location_ID (All_Locations.Last_Index);

   type Resolved_Location is record
      Resolved : Boolean := False;
      Position : Coord;
   end record;
   type Resolved_Array is array (Location_ID range <>) of Resolved_Location;

   function Solve_Constraints return Resolved_Array is
      Location_Count : constant Natural := Natural (All_Locations.Length);
      Intruction_Count : constant Natural := Natural (All_Instructions.Length);

      type Value_Type is new Long_Integer;
      package Matrices is new Integer_Matrices (Element_Type => Value_Type);
      use Matrices;

      type Matrix_Access is access Matrix;
      Equations : constant Matrix_Access := new Matrix
            (1 .. Constraint_Index (2 * Intruction_Count),
             1 .. Variable_Index (2 * Location_Count + 1));

      function Row_Constraint_Index (Instr_Index : Positive)
         return Constraint_Index is (Constraint_Index (Instr_Index) * 2 - 1);
      function Col_Constraint_Index (Instr_Index : Positive)
         return Constraint_Index is (Constraint_Index (Instr_Index) * 2);
      function Row_Variable_Index (ID : Location_ID)
         return Variable_Index is (Variable_Index (ID) * 2 - 1);
      function Col_Variable_Index (ID : Location_ID)
         return Variable_Index is (Variable_Index (ID) * 2);
      Constant_Index : constant Variable_Index := Equations'Last (2);

      Raw_Solutions : Solution_Array
         (Equations'First (2) .. Equations'Last (2) - 1);

      Results : Resolved_Array (Location_ID'First .. Last_ID);
   begin
      for C in Equations'Range (1) loop
         for V in Equations'Range (2) loop
            Equations (C, V) := 0;
         end loop;
      end loop;
      for I in All_Instructions.First_Index .. All_Instructions.Last_Index loop
         declare
            Instr : constant Instruction_Type := All_Instructions (I);
         begin
            case Instr.Kind is
               when Absolute =>
                  Equations (Row_Constraint_Index (I),
                          Row_Variable_Index (Instr.Target_ID)) := 1;
                  Equations (Row_Constraint_Index (I),
                          Constant_Index) := Value_Type (Instr.Position.Row);
                  Equations (Col_Constraint_Index (I),
                          Col_Variable_Index (Instr.Target_ID)) := 1;
                  Equations (Col_Constraint_Index (I),
                          Constant_Index) := Value_Type (Instr.Position.Col);
               when Relative =>
                  Equations (Row_Constraint_Index (I),
                          Row_Variable_Index (Instr.Target_ID)) := 1;
                  Equations (Row_Constraint_Index (I),
                          Row_Variable_Index (Instr.From_ID)) := -1;
                  Equations (Row_Constraint_Index (I),
                          Constant_Index) := Value_Type (Instr.Relative.Row);
                  Equations (Col_Constraint_Index (I),
                          Col_Variable_Index (Instr.Target_ID)) := 1;
                  Equations (Col_Constraint_Index (I),
                          Col_Variable_Index (Instr.From_ID)) := -1;
                  Equations (Col_Constraint_Index (I),
                          Constant_Index) := Value_Type (Instr.Relative.Col);
               when Between =>
                  Equations (Row_Constraint_Index (I),
                          Row_Variable_Index (Instr.Target_ID)) := 2;
                  Equations (Row_Constraint_Index (I),
                          Row_Variable_Index (Instr.ID1)) := -1;
                  Equations (Row_Constraint_Index (I),
                          Row_Variable_Index (Instr.ID2)) := -1;
                  Equations (Col_Constraint_Index (I),
                          Col_Variable_Index (Instr.Target_ID)) := 2;
                  Equations (Col_Constraint_Index (I),
                          Col_Variable_Index (Instr.ID1)) := -1;
                  Equations (Col_Constraint_Index (I),
                          Col_Variable_Index (Instr.ID2)) := -1;
            end case;
         end;
      end loop;

      Gaussian_Elimination (Equations.all);
      Raw_Solutions := Get_Solved (Equations.all);

      for ID in Results'Range loop
         if Raw_Solutions (Row_Variable_Index (ID)).State = Solved and then
            Raw_Solutions (Col_Variable_Index (ID)).State = Solved
         then
            Results (ID).Resolved := True;
            Results (ID).Position.Row :=
               Integer (Raw_Solutions (Row_Variable_Index (ID)).Value);
            Results (ID).Position.Col :=
               Integer (Raw_Solutions (Col_Variable_Index (ID)).Value);
         end if;
      end loop;

      return Results;
   end Solve_Constraints;

   Results : constant Resolved_Array := Solve_Constraints;

   function Get_Result (ID : Location_ID) return Coord is
   begin
      if Results (ID).Resolved then
         return Results (ID).Position;
      else
         raise Program_Error with
            "Location " & All_Locations (ID) & " not resolved";
      end if;
   end Get_Result;

   function Part_1 return String is
      (To_String (Get_Result (Shovel_ID)));
   function Part_2 return String is
      (To_String (Get_Result (X_ID)));
begin
   Put_Line ("Part 1: " & Part_1);
   Put_Line ("Part 2: " & Part_2);
end Day7;
