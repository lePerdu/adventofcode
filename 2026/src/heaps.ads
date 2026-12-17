with Ada.Containers.Vectors;
with Ada.Iterator_Interfaces;
with Ada.Containers.Indefinite_Holders;

generic
   type Element_Type is private;
   with function "<" (Left, Right : Element_Type) return Boolean is <>;
   --  TODO: Add Priority type like Unbounded_Priority_Queue?
package Heaps is
   use Ada.Containers;

   type Heap is tagged private;

   Empty_Heap : constant Heap;

   function Empty (Capacity : Count_Type) return Heap
      with Post => Empty'Result.Capacity >= Capacity;

--    type Constant_Reference_Type
--       (Element : not null access constant Element_Type) is private
--       with Implicit_Dereference => Element;
--
--    function Constant_Reference_First (Container : aliased Heap)
--       return Constant_Reference_Type;
--
--    type Reference_Type
--       (Element : not null access Element_Type) is private
--       with Implicit_Dereference => Element;
--
--    function Reference_First (Container : aliased in out Heap)
--       return Reference_Type;
--
   function Capacity (Container : Heap) return Count_Type;

   function Length (Container : Heap) return Count_Type;

   function Is_Empty (Container : Heap) return Boolean
      with Post => Is_Empty'Result = (Container.Length = 0);

   procedure Clear (Container : in out Heap)
      with Post => Container.Length = 0;

   procedure Reserve_Capacity (Container : in out Heap; Capacity : Count_Type)
      with Post => Container.Capacity >= Capacity;

   procedure Assign (Target : in out Heap; Source : Heap)
      with Post => Target.Length = Source.Length and then
                   Target.Capacity >= Source.Capacity;
   function Copy (Source : Heap; Capacity : Count_Type := 0)
      return Heap
      with Pre => Capacity = 0 or else Capacity >= Source.Length,
           Post => Copy'Result.Length = Source.Length and then
                   Copy'Result.Capacity >=
                     (if Capacity = 0 then Source.Length else Capacity);
   procedure Move (Target, Source : in out Heap)
      with Post => Target.Length = Source.Length'Old and
                   Target.Capacity >= Source.Capacity'Old;

   function First_Element (Container : Heap) return Element_Type
      with Pre => Container.Length > 0;
   procedure Delete_First (Container : in out Heap)
      with Pre => Container.Length > 0,
           Post => Container.Length = Container'Old.Length - 1;

   procedure Insert (Container : in out Heap; E : Element_Type)
      with Post => Container.Length = Container'Old.Length + 1;
private
   subtype Index_Type is Positive;
   subtype Extended_Index is Natural;

   package Vectors is new Ada.Containers.Vectors
      (Index_Type => Index_Type, Element_Type => Element_Type, "=" => "=");

   type Heap is tagged record
      Elements : Vectors.Vector;
   end record;

   Empty_Heap : constant Heap := (Elements => []);

   type Constant_Reference_Type
      (Element : not null access constant Element_Type) is null record;
   type Reference_Type
      (Element : not null access Element_Type) is null record;
end Heaps;
