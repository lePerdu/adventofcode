with Ada.Containers.Vectors;
with Grids;

generic
   type Index_Type is range <>;
package Bit_Grids is
   --  TODO: Is there a standard Ada naming convention here?
   --  TODO: is limited necessary here, or will the vector be copied
   --  auomatically?
   type Builder is limited private;

   type Bit is range 0 .. 1;

   --  TODO: Choose based on platform
   --  TODO: Make generic parameter?
   Chunk_Bits : constant Positive := 64;
   type Chunk is mod 2 ** Chunk_Bits - 1;

   package Chunk_Grids is new Grids (Index_Type, Bit);
   type Grid (Rows, Cols : Positive) is record
      --  TODO: Use dependent typing if possible
      Chunks : Chunk_Grids.Grid;
   end record;

   procedure Prepare_Row (B : in out Builder);
   procedure Append (B : in out Builder; V : Bit);
   --  Throws Constraint_Error if rows are not all the same length
   procedure End_Row (B : in out Builder);

   function Build (B : Builder) return Grid;

   generic
      with function From_Character (C : Character) return Bit is <>;
   function Read_From_File (File_Name : String) return Grid;

   function Element_Or_Zero (G : Grid; Row, Col : Integer) return Bit;

   function Element (G : Grid; Row, Col : Integer) return Bit;
   procedure Replace_Element (G : Grid; Row, Col : Integer, Val : Bit);
private
   --  TODO: Use bitvector
   package Vectors is new Ada.Containers.Vectors
      (Positive, Bit);

   type Builder is limited record
      Rows, Cols, Cur_Row_Cols : Natural := 0;
      Data : Vectors.Vector;
   end record;
end Bit_Grids;
