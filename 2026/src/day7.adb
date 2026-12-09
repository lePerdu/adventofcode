with Ada.Containers.Indefinite_Vectors;
with Ada.Strings.Fixed;
with Ada.Strings.Maps.Constants;
with Ada.Text_IO; use Ada.Text_IO;

procedure Day7 is
   --  TODO: Constrain type to upper case
   subtype Location_Name is String;
   type Location_ID is new Positive;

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

   Shovel_ID : constant Location_ID := To_Location_ID ("SHOVEL");

   type Coord is record
      Row, Col : Integer;
   end record;

   type Coord_Delta is record
      Row, Col : Integer;
   end record;

   function "+" (C : Coord; D : Coord_Delta) return Coord is
      ((C.Row + D.Row, C.Col + D.Col));

   function Between (A, B : Coord) return Coord is
      Row : constant Integer := (A.Row + B.Row) / 2;
      Col : constant Integer := (A.Col + B.Col) / 2;
   begin
      pragma Assert (Row * 2 = A.Row + B.Row);
      pragma Assert (Col * 2 = A.Col + B.Col);
      return (Row, Col);
   end Between;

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
   All_Instructions : Instruction_Vectors.Vector;

   function Get_Instruction_For (ID : Location_ID) return Instruction_Type is
   begin
      for I of All_Instructions loop
         if I.Target_ID = ID then
            return I;
         end if;
      end loop;
      raise Constraint_Error with
         "No instruction for location ID: " & ID'Image;
   end Get_Instruction_For;

   Parse_Error : exception;
   procedure Parse_Line (Line : String) is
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
            All_Instructions.Append (Instr);
            return;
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

            All_Instructions.Append (Instr);
            return;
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

            All_Instructions.Append (Instr);
            return;
         end;
      end if;

      raise Parse_Error;
   end Parse_Line;

   procedure Read_Input (File_Name : String) is
      F : File_Type;
   begin
      Open (F, In_File, File_Name);
      while not End_Of_File (F) loop
         Parse_Line (Get_Line (F));
      end loop;
      Close (F);
   end Read_Input;

   function Part_1 return String is
      type Resolved_Location is record
         Resolved : Boolean := False;
         Position : Coord;
      end record;
      type Resolved_Array is array (Location_ID range <>) of Resolved_Location;
      Last_ID : constant Location_ID := Location_ID (All_Locations.Last_Index);
      Results : Resolved_Array (1 .. Last_ID);

      function Get_Position (ID : Location_ID) return Coord is
         Instr : constant Instruction_Type := Get_Instruction_For (ID);
         Result_Record : Resolved_Location renames Results (ID);
      begin
         if Result_Record.Resolved then
            return Result_Record.Position;
         else
            declare
               Position : Coord;
            begin
               case Instr.Kind is
                  when Absolute => Position := Instr.Position;
                  when Relative => Position :=
                     Get_Position (Instr.From_ID) + Instr.Relative;
                  when Between => Position := Between
                     (Get_Position (Instr.ID1), Get_Position (Instr.ID2));
               end case;
               Result_Record.Position := Position;
               Result_Record.Resolved := True;
               return Position;
            end;
         end if;
      end Get_Position;

      Result : constant Coord := Get_Position (Shovel_ID);
   begin
      return To_String (Result);
   end Part_1;

   function Part_2 return Natural is (0);
begin
   Read_Input ("input/day7.txt");

   Put_Line ("Part 1: " & Part_1);
   Put_Line ("Part 2:" & Part_2'Image);
end Day7;
