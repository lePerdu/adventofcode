with Ada.Containers.Vectors;
with Ada.Text_IO;

generic
   type Index_Type is range <>;
   type Element_Type is private;
package Grids is
   --  TODO: Is there a standard Ada naming convention here?
   --  TODO: is limited necessary here, or will the vector be copied
   --  auomatically?
   type Builder is limited private;

   type Grid is array (Index_Type range <>, Index_Type range <>)
      of Element_Type;

   procedure Prepare_Row (B : in out Builder);
   procedure Append (B : in out Builder; E : Element_Type);
   --  Throws Constraint_Error if rows are not all the same length
   procedure End_Row (B : in out Builder);

   type Row is array (Integer range <>) of Element_Type;
   --  Throws Constraint_Error if rows are not all the same length
   procedure Append_Row (B : in out Builder; New_Row : Row);

   function Build (B : Builder) return Grid;

   generic
      with function From_Character (C : Character) return Element_Type is <>;
   function Read_From_File (File_Name : String) return Grid;

   generic
      with function From_Character (C : Character) return Element_Type is <>;
   function Read_One_From_File (F : Ada.Text_IO.File_Type) return Grid;

   function Element_Or_Default
      (G : Grid; Row, Col : Integer; Default : Element_Type)
      return Element_Type;
private
   --  TODO: Can Vector index type be computed to be the smallest type large
   --  enough to hold Index_Type'Last * Index_Type'Last?
   package Vectors is new Ada.Containers.Vectors
      (Index_Type => Positive, Element_Type => Element_Type);

   subtype Count_Type is Index_Type'Base;

   type Builder is limited record
      Rows, Cols, Cur_Row_Cols : Count_Type := 0;
      Data : Vectors.Vector;
   end record;
end Grids;
