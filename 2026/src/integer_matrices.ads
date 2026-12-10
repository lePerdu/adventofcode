generic
   --  TODO: Accept custom index type. Different for each axis?
   --  TODO: Accept fixed/floating point as well?
   --  Would that need a separate package?
   type Element_Type is range <>;
package Integer_Matrices is
   type Constraint_Index is new Positive;
   type Variable_Index is new Positive;

   type Matrix is
      array (Constraint_Index range <>, Variable_Index range <>)
      of Element_Type;

   procedure Gaussian_Elimination (M : in out Matrix);

   type Solution_State is (Unbound, Non_Integral, Solved);
   type Solution is record
      State : Solution_State;
      Value : Element_Type;
   end record;
   type Solution_Array is array (Variable_Index range <>) of Solution;

   --  Meant to be called after Gaussian_Elimination
   function Get_Solved (M : Matrix) return Solution_Array;
end Integer_Matrices;
