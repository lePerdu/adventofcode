with Ada.Containers.Hashed_Maps;
with Ada.Containers.Vectors;
with Ada.Strings.Fixed;
with Ada.Text_IO; use Ada.Text_IO;
with Ada.Strings.Maps;
with Ada.Strings.Maps.Constants;
with Interfaces;
with Grids;

procedure Day12 is
   type Cell is (Empty, Wall);
   type Room_ID is new Character;

   Room_ID_Character_Set : constant Ada.Strings.Maps.Character_Set :=
      Ada.Strings.Maps.Constants.Alphanumeric_Set;

   package Recursive_Grids is new Grids
      (Index_Type => Positive, Element_Type => Room_ID);
   type Recursive_Grid_Access is access constant Recursive_Grids.Grid;

   package Mundane_Grids is new Grids
      (Index_Type => Positive, Element_Type => Cell);
   type Mundane_Grid_Access is access constant Mundane_Grids.Grid;

   type Room_Schematic is record
      ID : Room_ID;
      Recursive_Map : Recursive_Grid_Access;
      Mundane_Map : Mundane_Grid_Access;
   end record;

   function Hash (ID : Room_ID) return Ada.Containers.Hash_Type is
      (Room_ID'Pos (ID));

   package Room_Schematic_Maps is new Ada.Containers.Hashed_Maps
      (Key_Type        => Room_ID,
       Element_Type    => Room_Schematic,
       Hash            => Hash,
       Equivalent_Keys => "=");
   subtype Room_Schematic_Map is Room_Schematic_Maps.Map;

   function Read_Input (File_Name : String) return Room_Schematic_Map is
      F : File_Type;

      Parse_Error : exception;

      function From_Character (C : Character) return Room_ID is
         (if Ada.Strings.Maps.Is_In (C, Room_ID_Character_Set)
            then Room_ID (C) else raise Parse_Error);
      function Read_Recursive_Grid is new Recursive_Grids.Read_One_From_File;

      function From_Character (C : Character) return Cell is
         (case C is
            when '.' => Empty,
            when '#' => Wall,
            when others => raise Parse_Error);
      function Read_Mundane_Grid
         is new Mundane_Grids.Read_One_From_File;

      function Parse_Room_Header (Line : String) return Room_ID is
         use Ada.Strings.Fixed;
         Template : constant String := "Room ""?"":";
         ID_Index : constant Positive := Index (Template, "?");
         Expected : String := Template;
      begin
         if Line'Length /= Template'Length then
            raise Parse_Error;
         end if;
         Expected (ID_Index) := Line (Line'First + ID_Index - 1);
         if Line /= Expected then
            raise Parse_Error;
         end if;
         return From_Character (Expected (ID_Index));
      end Parse_Room_Header;

      procedure Expect_Empty_Line is
      begin
         if Get_Line (F) /= "" then
            raise Parse_Error;
         end if;
      end Expect_Empty_Line;

      procedure Expect_Empty_Line_Or_Eof is
      begin
         if not End_Of_File (F) then
            Expect_Empty_Line;
         end if;
      end Expect_Empty_Line_Or_Eof;

      Result : Room_Schematic_Map;
      Schematic : Room_Schematic;
   begin
      Open (F, In_File, File_Name);
      while not End_Of_File (F) loop
         Schematic.ID := Parse_Room_Header (Get_Line (F));
         Expect_Empty_Line;
         Schematic.Recursive_Map :=
            new Recursive_Grids.Grid'(Read_Recursive_Grid (F));
         Schematic.Mundane_Map :=
            new Mundane_Grids.Grid'(Read_Mundane_Grid (F));
         Expect_Empty_Line_Or_Eof;

         Result.Insert (Schematic.ID, Schematic);
      end loop;
      Close (F);
      return Result;
   end Read_Input;

   All_Schematics : constant Room_Schematic_Map :=
      Read_Input ("input/day12-example.txt");

   function Validate_Consistent_Map_Size (Schematics : Room_Schematic_Map)
      return Positive
   is
      Size : Positive;
   begin
      if Schematics.Is_Empty then
         raise Constraint_Error with "No schematics found";
      end if;
      Size := Schematics (Schematics.First).Recursive_Map'Length (1);
      for S of Schematics loop
         if S.Recursive_Map'Length (1) /= Size or else
            S.Recursive_Map'Length (2) /= Size or else
            S.Mundane_Map'Length (1) /= Size or else
            S.Mundane_Map'Length (2) /= Size
         then
            raise Constraint_Error with
               "Size mismatch: Room " & Character (S.ID);
         end if;
      end loop;
      return Size;
   end Validate_Consistent_Map_Size;

   Map_Size : constant Positive :=
      Validate_Consistent_Map_Size (All_Schematics);
   Map_Midpoint : constant Positive := Map_Size / 2 + 1;

   type Coord is record
      Row, Col : Positive;
   end record;

   type Direction is (Up, Down, Left, Right);

   function "+" (Pos : Coord; Dir : Direction) return Coord is
      (case Dir is
         when Up => (Pos.Row - 1, Pos.Col),
         when Down => (Pos.Row + 1, Pos.Col),
         when Left => (Pos.Row, Pos.Col - 1),
         when Right => (Pos.Row, Pos.Col + 1));

   type Move_Count is range 0 .. Interfaces.Integer_64'Last;
   Not_Connected : constant Move_Count := 0;

   type Map_Cell_Distances is
      array (1 .. Map_Size, 1 .. Map_Size, Direction) of Move_Count;

   function Get_Mundane_Cell_Distances (Map : Mundane_Grids.Grid)
      return Map_Cell_Distances
   is
      Distances : Map_Cell_Distances :=
         [others => [others => [others => 1]]];

      procedure Set_Not_Connected (Row, Col : Natural; Dir : Direction) is
      begin
         if Row in 1 .. Map_Size and then Col in 1 .. Map_Size then
            Distances (Row, Col, Dir) := Not_Connected;
         end if;
      end Set_Not_Connected;
   begin
      for Col in 1 .. Map_Size loop
         Distances (1, Col, Up) := Not_Connected;
         Distances (Map_Size, Col, Down) := Not_Connected;
      end loop;
      for Row in 1 .. Map_Size loop
         Distances (Row, 1, Left) := Not_Connected;
         Distances (Row, Map_Size, Right) := Not_Connected;
      end loop;

      for Row in 1 .. Map_Size loop
         for Col in 1 .. Map_Size loop
            if Map (Row, Col) = Wall then
               for D in Direction loop
                  Distances (Row, Col, D) := Not_Connected;
               end loop;
               Set_Not_Connected (Row - 1, Col, Down);
               Set_Not_Connected (Row + 1, Col, Up);
               Set_Not_Connected (Row, Col - 1, Right);
               Set_Not_Connected (Row, Col + 1, Left);
            end if;
         end loop;
      end loop;
      return Distances;
   end Get_Mundane_Cell_Distances;

   type Edge_Distances is array (Direction, Direction) of Move_Count;
   Edge_Directions : array (Direction) of Coord :=
      [Up    => (1, Map_Midpoint),
       Down  => (Map_Size, Map_Midpoint),
       Left  => (Map_Midpoint, 1),
       Right => (Map_Midpoint, Map_Size)];

   function Is_Edge (Row, Col : Positive) return Boolean is
      (for some Pos of Edge_Directions => Pos = (Row, Col));

   function Edge_Dir (Row, Col : Positive) return Direction
      with Pre => Is_Edge (Row, Col)
   is
   begin
      for D in Direction loop
         if Edge_Directions (D) = (Row, Col) then
            return D;
         end if;
      end loop;
      raise Constraint_Error;
   end Edge_Dir;

   procedure Show (D : Edge_Distances) is
   begin
      Put_Line (" Left => Up : " & D (Left, Up)'Image);
      Put_Line (" Left => Right : " & D (Left, Right)'Image);
      Put_Line (" Left => Down : " & D (Left, Down)'Image);
      Put_Line (" Up => Right : " & D (Up, Right)'Image);
      Put_Line (" Up => Down : " & D (Up, Down)'Image);
      Put_Line (" Right => Down : " & D (Right, Down)'Image);
   end Show;

   function Compute_Mundane_Exit_Distances (Map : Mundane_Grids.Grid)
      return Edge_Distances
   is
      Result : Edge_Distances := [others => [others => Not_Connected]];

      type Search is record
         Row, Col : Positive;
         Moves : Move_Count;
      end record;

      package Search_Vectors is new Ada.Containers.Vectors
         (Index_Type => Positive, Element_Type => Search);
      subtype Search_Queue is Search_Vectors.Vector;

      DFS_Queue : Search_Queue;

      Start_Dir : Direction;
      Distance_Grid : array (1 .. Map_Size, 1 .. Map_Size) of Move_Count;

      procedure Visit (Row, Col : Natural; Moves : Move_Count) is
      begin
         if Row in 1 .. Map_Size and then Col in 1 .. Map_Size and then
            Map (Row, Col) = Empty and then
            Distance_Grid (Row, Col) = Not_Connected
         then
            Distance_Grid (Row, Col) := Moves;
            DFS_Queue.Append (Search'(Row, Col, Moves));

            if Is_Edge (Row, Col) then
               Result (Start_Dir, Edge_Dir (Row, Col)) := Moves;
            end if;
         end if;
      end Visit;

      procedure Fill_From (Row, Col : Positive) is
      begin
         for V of Distance_Grid loop
            V := Not_Connected;
         end loop;
         DFS_Queue.Clear;
         Visit (Row, Col, 0);
         while not DFS_Queue.Is_Empty loop
            declare
               This : constant Search := DFS_Queue.Last_Element;
               Moves : constant Move_Count := This.Moves + 1;
            begin
               DFS_Queue.Delete_Last;
               Visit (This.Row - 1, This.Col, Moves);
               Visit (This.Row + 1, This.Col, Moves);
               Visit (This.Row, This.Col - 1, Moves);
               Visit (This.Row, This.Col + 1, Moves);
            end;
         end loop;
      end Fill_From;
   begin
      for Col in 1 .. Map_Size loop
         declare
            Expected : constant Cell := (if Col = Map_Midpoint
               then Empty else Wall);
         begin
            pragma Assert (Map (1, Col) = Expected);
            pragma Assert (Map (Map_Size, Col) = Expected);
         end;
      end loop;
      for Row in 1 .. Map_Size loop
         declare
            Expected : constant Cell := (if Row = Map_Midpoint
               then Empty else Wall);
         begin
            pragma Assert (Map (Row, 1) = Expected);
            pragma Assert (Map (Row, Map_Size) = Expected);
         end;
      end loop;

      Start_Dir := Up;
      Fill_From (1, Map_Midpoint);
      Start_Dir := Down;
      Fill_From (Map_Size, Map_Midpoint);
      Start_Dir := Left;
      Fill_From (Map_Midpoint, 1);
      Start_Dir := Right;
      Fill_From (Map_Midpoint, Map_Size);
      return Result;
   end Compute_Mundane_Exit_Distances;

   function Part_1 return Move_Count is
   begin
      for S of All_Schematics loop
         Put_Line (Character (S.ID) & ":");
         Show (Compute_Mundane_Exit_Distances (S.Mundane_Map.all));
      end loop;
      return 0;
   end Part_1;

   function Part_2 return Natural is (0);
begin
   Put_Line (Map_Size'Image);
   Put_Line ("Part 1:" & Part_1'Image);
   Put_Line ("Part 2:" & Part_2'Image);
end Day12;
