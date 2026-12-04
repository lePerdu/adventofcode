with Ada.Text_IO; use Ada.Text_IO;
with Grids;

procedure Day3 is
   type Cell is (Empty, Tree);
   package Cell_Grids is new Grids (Cell);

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

   function Square_At (Row, Col, Size : Positive) return Boolean is
      (Cell_Grids.Get (Map, Row, Col) = Tree and then
       Cell_Grids.Get (Map, Row, Col + Size) = Tree and then
       Cell_Grids.Get (Map, Row + Size, Col) = Tree and then
       Cell_Grids.Get (Map, Row + Size, Col + Size) = Tree);

   function Part_1 return Natural is
      Count : Natural := 0;
   begin
      for Row in 1 .. Map.Rows loop
         for Col in 1 .. Map.Cols loop
            for Size in 1 .. Map.Cols - Natural'Max (Row, Col) loop
               if Square_At (Row, Col, Size) then
                  Count := Count + 1;
               end if;
            end loop;
         end loop;
      end loop;
      return Count;
   end Part_1;

   function Get_Ext (G : Cell_Grids.Grid; Row, Col : Integer) return Cell is
      (Cell_Grids.Get_Default (G, Row, Col, Empty));

   function Rotated_Square_At (Row, Col, Size, R_Size : Integer)
   return Boolean is
      (Get_Ext (Map, Row, Col) = Tree and then
       Get_Ext (Map, Row + R_Size, Col + Size) = Tree and then
       Get_Ext (Map, Row + R_Size + Size, Col + Size - R_Size) = Tree and then
       Get_Ext (Map, Row + Size, Col - R_Size) = Tree);

   --  TODO: Parallelize
   function Part_2 return Natural is
      Count : Natural := 0;
   begin
      for Row in 1 .. Map.Rows loop
         for Col in 1 .. Map.Cols loop
            declare
               Min_Col_Delta : constant Natural := Col - 1;
               Max_Col_Delta : constant Natural := Map.Cols - Col;
               --  Min_Row_Delta : constant Natural := Row - 1;
               Max_Row_Delta : constant Natural := Map.Rows - Row;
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
