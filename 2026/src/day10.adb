with Ada.Containers.Indefinite_Vectors;
with Ada.Containers.Vectors;
with Ada.Text_IO; use Ada.Text_IO;
with Grids;
with Rings;
with Rings.Unbounded;

procedure Day10 is
   type Map_Cell is (Path, Crystal, Robot, Shelter);
   package Map_Grids is new Grids
      (Index_Type => Positive, Element_Type => Map_Cell);
   package Map_Vectors is new Ada.Containers.Indefinite_Vectors
      (Index_Type => Positive,
       Element_Type => Map_Grids.Grid,
       "=" => Map_Grids."=");

   type Coord is record
      Row, Col : Positive;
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

   type Answer_Type is range 0 .. 2 ** 64 - 1;

   function Part_1 return Answer_Type is
      package Coord_Vectors is new Ada.Containers.Vectors
        (Index_Type => Positive, Element_Type => Coord);

      function Get_Robot_Positions (Map : Map_Grids.Grid)
          return Coord_Vectors.Vector
      is
         Result : Coord_Vectors.Vector;
      begin
         for Row in Map'Range (1) loop
            for Col in Map'Range (2) loop
               if Map (Row, Col) = Robot then
                  Result.Append (Coord'(Row, Col));
               end if;
            end loop;
         end loop;
         return Result;
      end Get_Robot_Positions;

      function Path_Length_To_Shelter
         (Map : Map_Grids.Grid; Robot_Pos : Coord) return Natural
      is
         type Search_Point is record
            Position : Coord;
            Distance : Natural;
         end record;
         package Search_Rings is new Rings.Unbounded
            (Index_Type => Positive, Element_Type => Search_Point);
         use Ada.Containers;
         DFS_Queue : Search_Rings.Ring :=
            --  TODO: Reduce initial capacity once growing is implemented
            Search_Rings.Empty (Map'Length (1) * Map'Length (2));

         type Visited_Grid is array (Positive range <>, Positive range <>)
            of Boolean
            with Pack;
         Visited : Visited_Grid (Map'Range (1), Map'Range (2)) :=
            [others => [others => False]];

         procedure Visit (Row, Col, Distance : Natural) is
         begin
            if Visited (Row, Col) then
               return;
            end if;
            Visited (Row, Col) := True;
            DFS_Queue.Append
               ((Position => (Row, Col), Distance => Distance));
         end Visit;

         procedure Check_Direction (Row, Col : Natural; Distance : Natural) is
         begin
            if Row in Map'Range (1) and then Col in Map'Range (2) then
               if Map (Row, Col) /= Crystal then
                  Visit (Row, Col, Distance);
               end if;
            end if;
         end Check_Direction;
      begin
         Visit (Robot_Pos.Row, Robot_Pos.Col, 0);
         while not DFS_Queue.Is_Empty loop
            declare
               Next : constant Search_Point := DFS_Queue.First_Element;
            begin
               DFS_Queue.Delete_First;
               if Map (Next.Position.Row, Next.Position.Col) = Shelter then
                  return Next.Distance;
               end if;
               Check_Direction
                  (Next.Position.Row - 1,
                   Next.Position.Col,
                   Next.Distance + 1);
               Check_Direction
                  (Next.Position.Row + 1,
                   Next.Position.Col,
                   Next.Distance + 1);
               Check_Direction
                  (Next.Position.Row,
                   Next.Position.Col - 1,
                   Next.Distance + 1);
               Check_Direction
                  (Next.Position.Row,
                   Next.Position.Col + 1,
                   Next.Distance + 1);
            end;
         end loop;
         raise Program_Error;
      end Path_Length_To_Shelter;

      Answer : Answer_Type := 1;
   begin
      --  TODO: Make sure this doesn't copy maps
      for Map of Input loop
         declare
            Robots : constant Coord_Vectors.Vector :=
               Get_Robot_Positions (Map);
            Total_Dist : Natural := 0;
         begin
            for Pos of Robots loop
               Total_Dist := Total_Dist + Path_Length_To_Shelter (Map, Pos);
            end loop;
            Answer := Answer * Answer_Type (Total_Dist);
         end;
      end loop;
      return Answer;
   end Part_1;

   function Part_2 return Natural is (0);
begin
   Put_Line ("Part 1:" & Part_1'Image);
   Put_Line ("Part 2:" & Part_2'Image);
end Day10;
