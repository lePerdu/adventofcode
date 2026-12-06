with Ada.Containers; use Ada.Containers;
with Ada.Text_IO; use Ada.Text_IO;

package body Grids.Bits is
   use Vectors;

   procedure Prepare_Row (B : in out Builder) is
   begin
      pragma Assert (B.Cur_Row_Cols = 0);
      if B.Rows > 0 then
         B.Data.Reserve_Capacity (B.Data.Length + Count_Type (B.Cols));
      end if;
   end Prepare_Row;

   procedure Append (B : in out Builder; E : Bit) is
   begin
      B.Data.Append (E);
      B.Cur_Row_Cols := B.Cur_Row_Cols + 1;
   end Append;

   procedure End_Row (B : in out Builder) is
   begin
      if B.Rows = 0 then
         B.Cols := B.Cur_Row_Cols;
      elsif B.Cur_Row_Cols /= B.Cols then
         raise Constraint_Error with
            "Row length mismatch: row" & Natural'Image (B.Rows + 1) &
            " has length" & B.Cur_Row_Cols'Image &
            "; expectd" & B.Cols'Image;
      end if;
      B.Rows := B.Rows + 1;
      B.Cur_Row_Cols := 0;
   end End_Row;

   function Build (B : Builder) return Grid is
      Chunk_Rows : constant Positive := Positive(B.Rows + Chunk_Bits - 1) / Chunk_Bits;
      Chunk_Cols : constant Positive := Positive(B.Cols + Chunk_Bits - 1) / Chunk_Bits;

      --  TODO: Is this copied?
      G : Grid (Rows => B.Rows, Cols => B.Cols, Chunks =>);
   begin
      pragma Assert (B.Rows * B.Cols = Natural (B.Data.Length));
      --  TODO: Use G'Range or similar
      for Row in 1 .. B.Rows loop
         for Col in 1 .. B.Cols loop
            G (Row, Col) := B.Data (Row * B.Cols - B.Cols + Col);
         end loop;
      end loop;
      --  TODO: Does this always copy G?
      return G;
   end Build;

   function Read_From_File (File_Name : String) return Grid is
      F : File_Type;
      B : Builder;
   begin
      Open (F, In_File, File_Name);
      while not End_Of_File (F) loop
         Prepare_Row (B);
         for C of Get_Line (F) loop
            Append (B, From_Character (C));
         end loop;
         End_Row (B);
      end loop;
      Close (F);
      return Build (B);
   end Read_From_File;

   function Element (G : Grid; Row, Col : Integer) return Bit;
   procedure Replace_Element (G : Grid; Row, Col : Integer, Val : Bit);

   function Element_Or_Zero (G : Grid; Row, Col : Integer) return Bit is
   begin
      --  TODO: Is there `if X in (0, G.Rows)`?
      if 0 < Row and then Row <= G'Length (1) and then
         0 < Col and then Col <= G'Length (2)
      then
         return G (Row, Col);
      else
         return 0;
      end if;
   end Element_Or_Default;
end Grids.Bits;
