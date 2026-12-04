with Ada.Text_IO; use Ada.Text_IO;
with Grids;

procedure Day3 is
   type Cell is (Empty, Tree);
   package Cell_Grids is new Grids (Positive, Cell);

   function From_Char (C : Character) return Cell is
   begin
      case C is
         when '.' => return Empty;
         when '#' => return Tree;
         when others =>
            raise Data_Error with "Invalid cell character: " & C;
      end case;
   end From_Char;

   function Read_Input is new Cell_Grids.Read_From_File (From_Char);
   Map : constant Cell_Grids.Grid := Read_Input ("input/day3.txt");
   Map_Rows : Positive renames Map'Length (1);
   Map_Cols : Positive renames Map'Length (2);

   function Square_At (Row, Col, Size : Positive) return Boolean is
      (Map (Row, Col) = Tree and then
       Map (Row, Col + Size) = Tree and then
       Map (Row + Size, Col) = Tree and then
       Map (Row + Size, Col + Size) = Tree);

   function Part_1 return Natural is
      Count : Natural := 0;
   begin
      for Row in Map'Range (1) loop
         for Col in Map'Range (2) loop
            for Size in 1 .. Map_Cols - Natural'Max (Row, Col) loop
               if Square_At (Row, Col, Size) then
                  Count := Count + 1;
               end if;
            end loop;
         end loop;
      end loop;
      return Count;
   end Part_1;

   function Get_Or_Empty (Row, Col : Integer) return Cell is
      (Cell_Grids.Element_Or_Default (Map, Row, Col, Empty));

   function Rotated_Square_At (Row, Col, Size, R_Size : Integer)
   return Boolean is
      (Get_Or_Empty (Row, Col) = Tree and then
       Get_Or_Empty (Row + R_Size, Col + Size) = Tree and then
       Get_Or_Empty (Row + R_Size + Size, Col + Size - R_Size) = Tree and then
       Get_Or_Empty (Row + Size, Col - R_Size) = Tree);

   --  TODO: Parallelize
   function Part_2 return Natural is
      Count : Natural := 0;
   begin
      for Row in Map'Range (1) loop
         for Col in Map'Range (2) loop
            declare
               Min_Col_Delta : constant Natural := Col - 1;
               Max_Col_Delta : constant Natural := Map_Cols - Col;
               --  Min_Row_Delta : constant Natural := Row - 1;
               Max_Row_Delta : constant Natural := Map_Rows - Row;
               --  Some initial bounds checking to reduce the cases to check:
               --  Row + R_Size + Size <= Dim
               --  Col + Size <= Dim
               --  Col - R_Size >= 1
               --  =>
               --  Size <= Dim - Col
               --  R_Size <= Col - 1
               --  R_Size <= Dim - Row - Size
            begin
               for Size in 1 .. Max_Col_Delta loop
                  for R_Size in
                     0 .. Natural'Min (Min_Col_Delta, Max_Row_Delta - Size)
                  loop
                     if Rotated_Square_At (Row, Col, Size, R_Size)
                     then
                        Count := Count + 1;
                     end if;
                  end loop;
               end loop;
            end;
         end loop;
      end loop;
      return Count;
   end Part_2;
begin
   Put_Line ("Part 1:" & Part_1'Image);
   Put_Line ("Part 2:" & Part_2'Image);
end Day3;
