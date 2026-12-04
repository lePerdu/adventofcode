with Ada.Containers; use Ada.Containers;
with Ada.Text_IO; use Ada.Text_IO;

package body Grids is
   use Vectors;

   procedure Prepare_Row (B : in out Builder) is
   begin
      pragma Assert (B.Cur_Row_Cols = 0);
      if B.Rows > 0 then
         B.Data.Reserve_Capacity (B.Data.Length + Count_Type (B.Cols));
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
            "Row length mismatch: row" & Natural'Image (B.Rows + 1) &
            " has length" & B.Cur_Row_Cols'Image &
            "; expectd" & B.Cols'Image;
      end if;
      B.Rows := B.Rows + 1;
      B.Cur_Row_Cols := 0;
   end End_Row;

   procedure Append_Row (B : in out Builder; New_Row : Row) is
   begin
      Prepare_Row (B);
      --  TODO: Is there an "append array" call?
      for E of New_Row loop
         B.Data.Append (E);
      end loop;
      End_Row (B);
   end Append_Row;

   function Build (B : Builder) return Grid is
      Length : constant Natural := B.Rows * B.Cols;
      Data : constant Data_Access := new Grid_Data (0 .. Length - 1);
      -- G : Grid :=
      --    (Rows => B.Rows,
      --     Cols => B.Cols,
      --     Data => Grid_Data (0 .. Length - 1));
   begin
      pragma Assert (Length = Natural (B.Data.Length));
      for I in B.Data.First_Index .. B.Data.Last_Index loop
         Data (I) := B.Data (I);
      end loop;
      return (Rows => B.Rows, Cols => B.Cols, Data => Data);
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

   function Make (Default : Element_Type; Rows, Cols : Natural) return Grid is
      Length : constant Natural := Rows * Cols;
      --  TODO: Is there a way to return the literal directly?
      -- G : constant Grid :=
      --    (Rows => Rows, Cols => Cols, Data => new Grid_Data (0 .. Length - 1));
      Data : constant Data_Access := new Grid_Data (0 .. Length - 1);
   begin
      for I in Data'Range loop
         Data (I) := Default;
      end loop;
      return (Rows => Rows, Cols => Cols, Data => Data);
   end Make;

   function Rows (G : Grid) return Natural is (G.Rows);
   function Cols (G : Grid) return Natural is (G.Cols);

   function Get (G : Grid; Row, Col : Positive) return Element_Type is
      I : constant Natural := (Natural (Row) - 1) * G.Rows + Natural (Col) - 1;
   begin
      pragma Assert (Row <= G.Rows);
      pragma Assert (Col <= G.Cols);
      return G.Data (I);
   end Get;

   function Get_Default (G : Grid; Row, Col : Integer; Default : Element_Type)
      return Element_Type is
   begin
      --  TODO: Is there `if X in (0, G.Rows)`?
      if 0 < Row and then Row <= G.Rows and then
         0 < Col and then Col <= G.Cols
      then
         return Get (G, Row, Col);
      else
         return Default;
      end if;
   end Get_Default;

   procedure Set (G : in out Grid; Row, Col : Positive; Val : Element_Type) is
      I : constant Natural := (Natural (Row) - 1) * G.Rows + Natural (Col) - 1;
   begin
      pragma Assert (Row <= G.Rows);
      pragma Assert (Col <= G.Cols);
      G.Data (I) := Val;
   end Set;
end Grids;
