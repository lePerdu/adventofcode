with Ada.Iterator_Interfaces;
with Ada.Containers.Indefinite_Holders;
with Rings.Bounded;

generic
   type Index_Type is range <>;
   type Element_Type is private;
   with function "=" (Left, Right : Element_Type) return Boolean is <>;
package Rings.Unbounded is
   use Ada.Containers;

   type Ring is tagged private
      with Constant_Indexing => Constant_Reference,
           Variable_Indexing => Reference,
           Default_Iterator => Iterate,
           Iterator_Element => Element_Type;

   subtype Extended_Index is
         Index_Type'Base range
            Index_Type'First - 1 ..
            Index_Type'Min (Index_Type'Base'Last - 1, Index_Type'Last) + 1;
   No_Index : constant Extended_Index := Extended_Index'First;
   Empty_Ring : constant Ring;

   function Empty (Capacity : Count_Type) return Ring
      with Post => Empty'Result.Capacity >= Capacity;

   type Cursor is private;
   No_Element : constant Cursor;

   function First (R : Ring) return Cursor;
   function Last (R : Ring) return Cursor;
   function Next (Position : Cursor) return Cursor;
   function Previous (Position : Cursor) return Cursor;
   function Has_Element (Position : Cursor) return Boolean;
   function Has_Element (R : Ring; Position : Cursor) return Boolean;
   function Element (R : Ring; Position : Cursor) return Element_Type
      with Pre => Has_Element (R, Position);
   function Element (Position : Cursor) return Element_Type
      with Pre => Has_Element (Position);

   type Constant_Reference_Type
      (Element : not null access constant Element_Type) is private
      with Implicit_Dereference => Element;

   function Constant_Reference (R : aliased Ring; Index : Index_Type)
      return Constant_Reference_Type
      with Pre => Index in R.First_Index .. R.Last_Index;
   function Constant_Reference (R : aliased Ring; Position : Cursor)
      return Constant_Reference_Type
      with Pre => Has_Element (R, Position);

   type Reference_Type
      (Element : not null access Element_Type) is private
      with Implicit_Dereference => Element;

   function Reference (R : aliased in out Ring; Index : Index_Type)
      return Reference_Type
      with Pre => Index in R.First_Index .. R.Last_Index;
   function Reference (R : aliased in out Ring; Position : Cursor)
      return Reference_Type
      with Pre => Has_Element (R, Position);

   package Ring_Iterator_Interfaces is new
      Ada.Iterator_Interfaces (Cursor, Has_Element);

   function Iterate (R : Ring)
      return Ring_Iterator_Interfaces.Reversible_Iterator'Class;

   overriding function "=" (Left, Right : Ring) return Boolean;

   function Capacity (R : Ring) return Count_Type;

   function Length (R : Ring) return Count_Type;

   function Is_Empty (R : Ring) return Boolean
      with Post => Is_Empty'Result = (R.Length = 0);

   procedure Clear (R : in out Ring)
      with Post => R.Length = 0;

   procedure Reserve_Capacity (R : in out Ring; Capacity : Count_Type)
      with Post => R.Capacity >= Capacity;

   procedure Assign (Target : in out Ring; Source : Ring)
      with Post => Target.Length = Source.Length and then
                   Target.Capacity >= Source.Capacity;
   function Copy (Source : Ring; Capacity : Count_Type := 0)
      return Ring
      with Pre => Capacity = 0 or else Capacity >= Source.Length,
           Post => Copy'Result.Length = Source.Length and then
                   Copy'Result.Capacity >=
                     (if Capacity = 0 then Source.Length else Capacity);

   pragma Unevaluated_Use_Of_Old (Allow);
   procedure Move (Target, Source : in out Ring)
      with Post => Target.Length = Source.Length'Old and then
                   Target.Capacity >= Source.Capacity'Old;

   function Element (R : Ring; I : Index_Type) return Element_Type
      with Pre => I in R.First_Index .. R.Last_Index;
   procedure Replace_Element
      (R : in out Ring; I : Index_Type; E : Element_Type)
      with Pre => I in R.First_Index .. R.Last_Index;

   function Last_Index (R : Ring) return Extended_Index
      with Post => (if Length (R) = 0
                     then Last_Index'Result = No_Index
                     else Count_Type (Last_Index'Result - Index_Type'First) =
                        Length (R) - 1);
   function Last_Element (R : Ring) return Element_Type
      with Pre => R.Length > 0;
   procedure Append (R : in out Ring; E : Element_Type)
      with Post => R.Length = R'Old.Length + 1;
   procedure Delete_Last (R : in out Ring)
      with Pre => R.Length > 0,
           Post => R.Length = R'Old.Length - 1;

   function First_Index (R : Ring) return Index_Type
      with Post => First_Index'Result = Index_Type'First;
   function First_Element (R : Ring) return Element_Type
      with Pre => R.Length > 0;
   procedure Prepend (R : in out Ring; E : Element_Type)
      with Post => R.Length = R'Old.Length + 1;
   procedure Delete_First (R : in out Ring)
      with Pre => R.Length > 0,
           Post => R.Length = R'Old.Length - 1;
private
   package Bounded_Rings is new Rings.Bounded
      (Index_Type => Index_Type, Element_Type => Element_Type, "=" => "=");
   package Ring_Holders is new Ada.Containers.Indefinite_Holders
      (Element_Type => Bounded_Rings.Ring, "=" => Bounded_Rings."=");

   type Ring is tagged record
      Bounded : Ring_Holders.Holder;
   end record;

   Empty_Ring : constant Ring := (Bounded => Ring_Holders.Empty_Holder);

   type Constant_Reference_Type
      (Element : not null access constant Element_Type) is null record;
   type Reference_Type
      (Element : not null access Element_Type) is null record;

   type Ring_Access is access all Ring
      with Storage_Size => 0;

   type Cursor is record
      Container : Ring_Access;
      Index : Index_Type;
   end record;

   No_Element : constant Cursor :=
      (Container => null, Index => Index_Type'First);

   type Iterator is new Ring_Iterator_Interfaces.Reversible_Iterator with
      record
         Container : Ring_Access;
      end record;

   overriding function First (Object : Iterator) return Cursor;
   overriding function Last (Object : Iterator) return Cursor;
   overriding function Next (Object : Iterator; Position : Cursor)
      return Cursor;
   overriding function Previous (Object : Iterator; Position : Cursor)
      return Cursor;
end Rings.Unbounded;
