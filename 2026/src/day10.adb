with Ada.Containers.Hashed_Maps;
with Ada.Containers.Indefinite_Vectors;
with Ada.Containers.Vectors;
with Ada.Text_IO; use Ada.Text_IO;
with Heaps;
with Interfaces; use Interfaces;
with Grids;
with Rings.Unbounded;

with Ada.Real_Time; use Ada.Real_Time;

procedure Day10 is
   type Map_Cell is (Path, Crystal, Robot, Shelter);

   subtype Small_Integer is Integer_8;
   subtype Small_Positive is Small_Integer range 1 .. Small_Integer'Last;

   package Map_Grids is new Grids
      (Index_Type => Small_Positive, Element_Type => Map_Cell);

   package Map_Vectors is new Ada.Containers.Indefinite_Vectors
      (Index_Type => Positive,
       Element_Type => Map_Grids.Grid,
       "=" => Map_Grids."=");

   type Coord is record
      Row, Col : Small_Positive;
   end record;

   Parse_Error : exception;

   function Read_Input (File_Name : String) return Map_Vectors.Vector is
      F : File_Type;
      Result : Map_Vectors.Vector;

      function From_Character (C : Character) return Map_Cell is
         (case C is
            when '.' => Path,
            when '#' => Crystal,
            when '@' => Robot,
            when 'S' => Shelter,
            when others => raise Parse_Error);

      function Read_One is new Map_Grids.Read_One_From_File;
   begin
      Open (F, In_File, File_Name);
      while not End_Of_File (F) loop
         Result.Append (Read_One (F));
      end loop;
      Close (F);
      return Result;
   end Read_Input;

   Input : constant Map_Vectors.Vector :=
      Read_Input ("input/day10.txt");

   package Coord_Vectors is new Ada.Containers.Vectors
      (Index_Type => Positive, Element_Type => Coord);
   subtype Coord_Vector is Coord_Vectors.Vector;

   function Get_Positions (Map : Map_Grids.Grid; Cell_Type : Map_Cell)
      return Coord_Vectors.Vector
   is
      Result : Coord_Vectors.Vector;
   begin
      for Row in Map'Range (1) loop
         for Col in Map'Range (2) loop
            if Map (Row, Col) = Cell_Type then
               Result.Append (Coord'(Row, Col));
            end if;
         end loop;
      end loop;
      return Result;
   end Get_Positions;

   type Move_Count is new Integer_16 range 0 .. Integer_16'Last;
   Not_Reached : constant Move_Count := Move_Count'Last;

   type Move_Count_Grid is
      array (Small_Positive range <>, Small_Positive range <>)
      of Move_Count
      with Default_Component_Value => Not_Reached;

   function Compute_Move_Count_Grid
      (Map : Map_Grids.Grid; From : Coord) return Move_Count_Grid
   is
      package Search_Rings is new Rings.Unbounded
         (Index_Type => Positive, Element_Type => Coord);
      DFS_Queue : Search_Rings.Ring;

      Visited : Move_Count_Grid (Map'Range (1), Map'Range (2));

      procedure Visit (Row, Col : Small_Positive; Distance : Move_Count) is
      begin
         if Visited (Row, Col) /= Not_Reached then
            return;
         end if;
         Visited (Row, Col) := Distance;
         DFS_Queue.Append ((Row, Col));
      end Visit;

      procedure Check_Direction
         (Row, Col : Small_Positive; Distance : Move_Count)
      is
      begin
         if Row in Map'Range (1) and then Col in Map'Range (2) then
            if Map (Row, Col) /= Crystal then
               Visit (Row, Col, Distance + 1);
            end if;
         end if;
      end Check_Direction;
   begin
      Visit (From.Row, From.Col, 0);
      while not DFS_Queue.Is_Empty loop
         declare
            Next : constant Coord := DFS_Queue.First_Element;
            Dist : constant Move_Count := Visited (Next.Row, Next.Col);
         begin
            pragma Assert (Dist /= Not_Reached);
            DFS_Queue.Delete_First;
            Check_Direction (Next.Row - 1, Next.Col, Dist);
            Check_Direction (Next.Row + 1, Next.Col, Dist);
            Check_Direction (Next.Row, Next.Col - 1, Dist);
            Check_Direction (Next.Row, Next.Col + 1, Dist);
         end;
      end loop;
      return Visited;
   end Compute_Move_Count_Grid;

   procedure Merge (Target : in out Move_Count_Grid; Source : Move_Count_Grid)
   is
   begin
      pragma Assert (Target'First (1) = Source'First (1));
      pragma Assert (Target'Last (1) = Source'Last (1));
      pragma Assert (Target'First (2) = Source'First (2));
      pragma Assert (Target'Last (2) = Source'Last (2));
      for Row in Target'Range (1) loop
         for Col in Target'Range (2) loop
            if Source (Row, Col) /= Not_Reached then
               if Target (Row, Col) /= Not_Reached then
                  raise Constraint_Error with "Robot regions overlap";
               end if;
               Target (Row, Col) := Source (Row, Col);
            end if;
         end loop;
      end loop;
   end Merge;

   function Compute_Move_Count_Grid_To_Shelters (Map : Map_Grids.Grid)
      return Move_Count_Grid
   is
      Shelter_Positions : constant Coord_Vector :=
         Get_Positions (Map, Shelter);
      Complete_Move_Count_Grid :
         Move_Count_Grid (Map'Range (1), Map'Range (2));
   begin
      for Pos of Shelter_Positions loop
         Merge
            (Complete_Move_Count_Grid, Compute_Move_Count_Grid (Map, Pos));
      end loop;
      return Complete_Move_Count_Grid;
   end Compute_Move_Count_Grid_To_Shelters;

   type Answer_Type is range 0 .. 2 ** 64 - 1;

   function Part_1 return Answer_Type is
      function Map_Total (Map : Map_Grids.Grid) return Move_Count is
         Move_Count_To_Shelter :
            constant Move_Count_Grid (Map'Range (1), Map'Range (2)) :=
               Compute_Move_Count_Grid_To_Shelters (Map);
         Total_Dist : Move_Count := 0;
      begin
         for Pos of Get_Positions (Map, Robot) loop
            Total_Dist := Total_Dist +
               Move_Count_To_Shelter (Pos.Row, Pos.Col);
         end loop;
         return Total_Dist;
      end Map_Total;

      Answer : Answer_Type := 1;
   begin
      --  TODO: Make sure this doesn't copy maps
      for Map of Input loop
         Answer := Answer * Answer_Type (Map_Total (Map));
      end loop;
      return Answer;
   end Part_1;

   function Part_2 return Answer_Type is
      function Path_Length_To_Shelter (Map : Map_Grids.Grid)
         return Move_Count
      is
         Robot_Positions_Vector : constant Coord_Vector :=
            Get_Positions (Map, Robot);
         Robot_Count : constant Ada.Containers.Count_Type :=
            Robot_Positions_Vector.Length;

         --  Convert to array so objects can be allocated inline
         type Robot_Positions_Array is array (1 .. Robot_Count) of Coord;
         Initial_Robot_Positions : constant Robot_Positions_Array :=
            [for C of Robot_Positions_Vector => C];

         Move_Count_To_Shelter :
            constant Move_Count_Grid (Map'Range (1), Map'Range (2)) :=
               Compute_Move_Count_Grid_To_Shelters (Map);

         function Estimate_Remaining (Positions : Robot_Positions_Array)
            return Move_Count
         is
            Farthest : Move_Count := 0;
         begin
            for Pos of Positions loop
               Farthest := Move_Count'Max
                  (Farthest, Move_Count_To_Shelter (Pos.Row, Pos.Col));
            end loop;
            return Farthest + 1;
         end Estimate_Remaining;

         type Search_Point is record
            Positions : Robot_Positions_Array;
            Distance, Distance_Estimate : Move_Count;
         end record;
         function Estimate_Before (Left, Right : Search_Point)
            return Boolean is
               (Left.Distance_Estimate < Right.Distance_Estimate);

         package Search_Heaps is new Heaps
            (Element_Type => Search_Point, "<" => Estimate_Before);
         DFS_Queue : Search_Heaps.Heap;
         --  package Search_Rings is new Rings.Unbounded
         --     (Index_Type => Positive, Element_Type => Search_Point);
         --  DFS_Queue : Search_Rings.Ring;

         function Hash (C : Coord) return Ada.Containers.Hash_Type is
            use Ada.Containers;
         begin
            return Hash_Type (C.Row) * 31 + Hash_Type (C.Col);
         end Hash;

         function Hash (P : Robot_Positions_Array)
            return Ada.Containers.Hash_Type
         is
            use Ada.Containers;
            Result : Hash_Type := 0;
         begin
            for C of P loop
               Result := Result * 31 + Hash (C);
            end loop;
            return Result;
         end Hash;

         package Visited_Maps is new Ada.Containers.Hashed_Maps
            (Key_Type => Robot_Positions_Array,
             Element_Type => Move_Count,
             Hash => Hash,
             Equivalent_Keys => "=");
         Visited : Visited_Maps.Map;

         procedure Visit
            (Positions : Robot_Positions_Array; Distance : Move_Count)
         is
            Cursor : constant Visited_Maps.Cursor := Visited.Find (Positions);
         begin
            if Visited_Maps.Has_Element (Cursor) then
               if Distance < Visited (Cursor) then
                  Visited (Cursor) := Distance;
                  --  TODO: Remove old entry from here? Should be OK to keep
                  --  it, but it fills up the queue more than necessary
                  DFS_Queue.Insert
                     ((Positions => Positions,
                       Distance => Distance,
                       Distance_Estimate =>
                           Distance + Estimate_Remaining (Positions)));
               end if;
            else
               Visited.Insert (Positions, Distance);
               DFS_Queue.Insert
                  ((Positions => Positions,
                    Distance => Distance,
                    Distance_Estimate =>
                        Distance + Estimate_Remaining (Positions)));
            end if;
         end Visit;

         procedure Check_Direction
            (Positions : Robot_Positions_Array;
             DRow, DCol : Small_Integer;
             Distance : Move_Count)
         is
            New_Positions : Robot_Positions_Array;
            Any_Moved : Boolean := False;
         begin
            for I in Positions'Range loop
               declare
                  Pos : constant Coord := Positions (I);
                  Row : constant Small_Positive := Pos.Row + DRow;
                  Col : constant Small_Positive := Pos.Col + DCol;
               begin
                  if Map (Row, Col) = Crystal then
                     New_Positions (I) := Pos;
                  else
                     New_Positions (I) := (Row, Col);
                     Any_Moved := True;
                  end if;
               end;
            end loop;
            if Any_Moved then
               Visit (New_Positions, Distance + 1);
            end if;
         end Check_Direction;

         function All_Sheltered (Positions : Robot_Positions_Array)
            return Boolean
         is
         begin
            for C of Positions loop
               if Map (C.Row, C.Col) /= Shelter then
                  return False;
               end if;
            end loop;
            return True;
         end All_Sheltered;
      begin
         Visit (Initial_Robot_Positions, 0);
         while not DFS_Queue.Is_Empty loop
            declare
               Next : constant Search_Point := DFS_Queue.First_Element;
            begin
               DFS_Queue.Delete_First;
               if All_Sheltered (Next.Positions) then
                  return Next.Distance;
               end if;

               Check_Direction (Next.Positions, -1, 0, Next.Distance);
               Check_Direction (Next.Positions, 1, 0, Next.Distance);
               Check_Direction (Next.Positions, 0, -1, Next.Distance);
               Check_Direction (Next.Positions, 0, 1, Next.Distance);
            end;
         end loop;
         raise Program_Error;
      end Path_Length_To_Shelter;

      Map_Totals : array (Input.First_Index .. Input.Last_Index) of Move_Count;

      task type Map_Task is
         entry Start (I : Positive);
         entry Done;
      end Map_Task;

      task body Map_Task is
         Index : Positive;
      begin
         accept Start (I : Positive) do
            Index := I;
         end Start;
         Map_Totals (Index) := Path_Length_To_Shelter (Input (Index));
         accept Done;
      end Map_Task;

      Map_Tasks : array (Input.First_Index .. Input.Last_Index) of Map_Task;

      Answer : Answer_Type := 1;
   begin
      for I in Input.First_Index .. Input.Last_Index loop
         Map_Tasks (I).Start (I);
      end loop;
      for I in Input.First_Index .. Input.Last_Index loop
         Map_Tasks (I).Done;
         Answer := Answer * Answer_Type (Map_Totals (I));
      end loop;
      return Answer;
   end Part_2;
begin
   Put_Line ("Part 1:" & Part_1'Image);
   Put_Line ("Part 2:" & Part_2'Image);
end Day10;
