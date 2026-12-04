with Ada.Containers.Vectors;

generic
   type Element_Type is private;
package Grids is
   --  TODO: Use bitvector?
   package Vectors is new Ada.Containers.Vectors
      (Natural, Element_Type);

   --  TODO: Is there a standard Ada naming convention here?
   --  TODO: Use private types?
   type Builder is private;

   --  Make tagged so G.Rows is useable
   --  TODO: Is that syntax worth making it tagged?
   --  TODO: Make copyable?
   type Grid is tagged limited private;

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

   function Make (Default : Element_Type; Rows, Cols : Natural) return Grid;
   function Rows (G : Grid) return Natural;
   function Cols (G : Grid) return Natural;
   function Get (G : Grid; Row, Col : Positive) return Element_Type;
   function Get_Default (G : Grid; Row, Col : Integer; Default : Element_Type)
      return Element_Type;
   procedure Set (G : in out Grid; Row, Col : Positive; Val : Element_Type);
private
   type Builder is record
      Rows, Cols, Cur_Row_Cols : Natural := 0;
      Data : Vectors.Vector;
   end record;

   --  TODO: Use bitvector?
   type Grid_Data is array (Natural range <>) of Element_Type;
   type Data_Access is access Grid_Data;

   type Grid is tagged limited record
      Rows, Cols : Natural;
      --  TODO: Make this a "raw pointer" since size is managed by Rows+Cols
      Data : Data_Access;
   end record;
end Grids;
