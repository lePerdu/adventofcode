package body Heaps is
   function Empty (Capacity : Count_Type) return Heap is
      (Elements => Vectors.Empty (Capacity));

--    function Constant_Reference_First (Container : aliased Heap)
--       return Constant_Reference_Type is
--          ((Element => Container.Elements.Constant_Reference
--             (Container.Elements.First_Index).Element));
--
--    function Reference_First (Container : aliased in out Heap)
--       return Reference_Type is
--          ((Element => Container.Elements.Reference
--             (Container.Elements.First_Index).Element));
--
   function Capacity (Container : Heap) return Count_Type is
      (Container.Elements.Capacity);

   function Length (Container : Heap) return Count_Type is
      (Container.Elements.Length);

   function Is_Empty (Container : Heap) return Boolean is
      (Container.Elements.Is_Empty);

   procedure Clear (Container : in out Heap) is
   begin
      Container.Elements.Clear;
   end Clear;

   procedure Reserve_Capacity
      (Container : in out Heap; Capacity : Count_Type)
   is
   begin
      Container.Elements.Reserve_Capacity (Capacity);
   end Reserve_Capacity;

   procedure Assign (Target : in out Heap; Source : Heap) is
   begin
      Target.Elements.Assign (Source.Elements);
   end Assign;

   function Copy (Source : Heap; Capacity : Count_Type := 0)
      return Heap is ((Elements => Vectors.Copy (Source.Elements, Capacity)));

   procedure Move (Target, Source : in out Heap) is
   begin
      Target.Elements.Move (Source.Elements);
   end Move;

   function First_Element (Container : Heap) return Element_Type is
      (Container.Elements.First_Element);

   function Parent_Index (Index : Index_Type) return Index_Type is
      (Index / 2)
      with Pre => Index > Index_Type'First,
           Inline;

   procedure Delete_First (Container : in out Heap) is
      Elems renames Container.Elements;
      Index : Index_Type := Index_Type'First;
   begin
      Elems (Index) := Elems.Last_Element;
      Elems.Delete_Last;
      loop
         declare
            Left : constant Index_Type := Index * 2;
            Right : constant Index_Type := Index * 2 + 1;
            Smallest : Index_Type := Index;
         begin
            if Left <= Elems.Last_Index and then
               Elems (Left) < Elems (Smallest)
            then
               Smallest := Left;
            end if;
            if Right <= Elems.Last_Index and then
               Elems (Right) < Elems (Smallest)
            then
               Smallest := Right;
            end if;

            if Smallest /= Index then
               Elems.Swap (Index, Smallest);
               Index := Smallest;
            else
               exit;
            end if;
         end;
      end loop;
   end Delete_First;

   procedure Insert (Container : in out Heap; E : Element_Type) is
      Index : Index_Type;
      Elems renames Container.Elements;
   begin
      Elems.Append (E);
      Index := Elems.Last_Index;
      while Index > Index_Type'First and then
         Elems (Index) < Elems (Parent_Index (Index))
      loop
         Elems.Swap (Index, Parent_Index (Index));
         Index := Parent_Index (Index);
      end loop;
   end Insert;
end Heaps;
