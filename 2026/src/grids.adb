with Ada.Containers; use Ada.Containers;
with Ada.Text_IO; use Ada.Text_IO;

package body Grids is
   use Vectors;

   procedure Prepare_Row (B : in out Builder) is
   begin
      pragma Assert (B.Cur_Row_Cols = 0);
      if B.Rows > 0 then
         B.Data.Reserve_Capacity
            (B.Data.Length + Ada.Containers.Count_Type (B.Cols));
      end if;
   end Prepare_Row;

   procedure Append (B : in out Builder; E : Element_Type) is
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
            "Row length mismatch: row" & Count_Type'Image (B.Rows + 1) &
            " has length" & B.Cur_Row_Cols'Image &
            "; expectd" & B.Cols'Image;
      end if;
      B.Rows := B.Rows + 1;
      B.Cur_Row_Cols := 0;
   end End_Row;

   procedure Append_Row (B : in out Builder; New_Row : Row) is
   begin
      Prepare_Row (B);
      for E of New_Row loop
         B.Data.Append (E);
      end loop;
      End_Row (B);
   end Append_Row;

   function Build (B : Builder) return Grid is
      G : Grid
         (Index_Type'First ..
            Index_Type (Index_Type'First + B.Rows - 1),
          Index_Type'First ..
            Index_Type (Index_Type'First + B.Cols - 1));
      Cursor : Vectors.Cursor := B.Data.First;
   begin
      pragma Assert
         (Ada.Containers.Count_Type (B.Rows) *
              Ada.Containers.Count_Type (B.Cols)
          = B.Data.Length);
      for Row in G'Range (1) loop
         for Col in G'Range (2) loop
            G (Row, Col) := B.Data (Cursor);
            Cursor := Vectors.Next (Cursor);
         end loop;
      end loop;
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

   function Read_One_From_File (F : Ada.Text_IO.File_Type) return Grid is
      B : Builder;
   begin
      while not End_Of_File (F) loop
         declare
            Line : constant String := Get_Line (F);
         begin
            exit when Line = "";

            Prepare_Row (B);
            for C of Line loop
               Append (B, From_Character (C));
            end loop;
            End_Row (B);
         end;
      end loop;
      return Build (B);
   end Read_One_From_File;

   function Element_Or_Default
      (G : Grid; Row, Col : Integer; Default : Element_Type)
      return Element_Type is
   begin
      if Row in Integer (G'First (1)) .. Integer (G'Last (1)) and then
         Col in Integer (G'First (2)) .. Integer (G'Last (2))
      then
         return G (Index_Type (Row), Index_Type (Col));
      else
         return Default;
      end if;
   end Element_Or_Default;
end Grids;
