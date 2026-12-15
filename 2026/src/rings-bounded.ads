generic
   type Index_Type is range <>;
   type Element_Type is private;
   with function "=" (Left, Right : Element_Type) return Boolean is <>;
package Rings.Bounded is
   use Ada.Containers;

   type Ring (Capacity : Count_Type) is tagged private;

   subtype Extended_Index is
         Index_Type'Base range
            Index_Type'First - 1 ..
            Index_Type'Min (Index_Type'Base'Last - 1, Index_Type'Last) + 1;
   No_Index : constant Extended_Index := Extended_Index'First;

   Empty_Ring : constant Ring;

   function Empty (Capacity : Count_Type) return Ring
      with Post => Empty'Result.Capacity = Capacity;

   function Length (R : Ring) return Count_Type;

   function Is_Empty (R : Ring) return Boolean
      with Post => Is_Empty'Result = (R.Length = 0);

   overriding function "=" (Left, Right : Ring) return Boolean;

   procedure Clear (R : in out Ring)
      with Post => R.Length = 0;

   procedure Assign (Target : in out Ring; Source : Ring)
      with Pre => Target.Capacity >= Source.Capacity,
           Post => Target.Length = Source.Length;
   function Copy (Source : Ring; Capacity : Count_Type := 0)
      return Ring
      with Pre => Capacity = 0 or else Capacity >= Source.Length,
           Post => Copy'Result.Length = Source.Length and then
                   Copy'Result.Capacity =
                     (if Capacity = 0 then Source.Capacity else Capacity);
   procedure Move (Target, Source : in out Ring)
      with Pre => Target.Capacity >= Source.Capacity,
           Post => Target.Length = Source.Length'Old;

   function Element (R : Ring; I : Index_Type) return Element_Type
      with Pre => I in R.First_Index .. R.Last_Index;
   procedure Replace_Element
      (R : in out Ring; I : Index_Type; E : Element_Type)
      with Pre => I in R.First_Index .. R.Last_Index;

   function First_Index (R : Ring) return Index_Type
      with Post => First_Index'Result = Index_Type'First;
   function First_Element (R : Ring) return Element_Type
      with Pre => R.Length > 0;
   procedure Prepend (R : in out Ring; E : Element_Type)
      with Pre => R.Length < R.Capacity,
           Post => R.Length = R'Old.Length + 1;
   procedure Delete_First (R : in out Ring)
      with Pre => R.Length > 0,
           Post => R.Length = R'Old.Length - 1;

   function Last_Index (R : Ring) return Extended_Index
      with Post => (if Length (R) = 0
                       then Last_Index'Result = No_Index
                       else Count_Type (Last_Index'Result - Index_Type'First) =
                            Length (R) - 1);
   function Last_Element (R : Ring) return Element_Type
      with Pre => R.Length > 0;
   procedure Append (R : in out Ring; E : Element_Type)
      with Pre => R.Length < R.Capacity,
            Post => R.Length = R'Old.Length + 1;
   procedure Delete_Last (R : in out Ring)
      with Pre => R.Length > 0,
            Post => R.Length = R'Old.Length - 1;
private
   type Ring_Data is array (Count_Type range <>) of Element_Type;
   type Ring (Capacity : Count_Type) is tagged record
      Offset : Count_Type := 0;
      Count : Count_Type := 0;
      Data : Ring_Data (1 .. Capacity);
   end record;

   Empty_Ring : constant Ring := (Capacity => 0, others => <>);
end Rings.Bounded;
