package body Rings.Unbounded is
   Default_Capacity : constant Count_Type := 16;
   Min_Capacity : constant Count_Type := Default_Capacity;

   use Ring_Holders;

   function Empty (Capacity : Count_Type) return Ring is
      ((Bounded => To_Holder (Bounded_Rings.Empty
         (Count_Type'Max (Capacity, Min_Capacity)))));

   function First (R : Ring) return Cursor is
      ((R'Unrestricted_Access, Index_Type'First));
   function Last (R : Ring) return Cursor is
      ((R'Unrestricted_Access, R.Last_Index));

   function Next (Position : Cursor) return Cursor is
   begin
      if Position.Container = null or else
         Position.Index >= Position.Container.Last_Index
      then
         return No_Element;
      else
         return (Position.Container, Position.Index + 1);
      end if;
   end Next;

   function Previous (Position : Cursor) return Cursor is
   begin
      if Position.Container = null or else
         Position.Index <= Position.Container.First_Index
      then
         return No_Element;
      else
         return (Position.Container, Position.Index - 1);
      end if;
   end Previous;

   function Has_Element (Position : Cursor) return Boolean is
      (Position.Container /= null and then
         Position.Index in
         Position.Container.First_Index .. Position.Container.Last_Index);
   function Has_Element (R : Ring; Position : Cursor) return Boolean is
      (Position.Container = R'Unrestricted_Access and then
         Position.Index in
         Position.Container.First_Index .. Position.Container.Last_Index);
   function Element (R : Ring; Position : Cursor) return Element_Type is
         (R.Element (Position.Index));
   function Element (Position : Cursor) return Element_Type is
      (Position.Container.Element (Position.Index));

   function Constant_Reference (R : aliased Ring; Index : Index_Type)
      return Constant_Reference_Type is
      ((Element => R.Bounded.Constant_Reference.Constant_Reference
                     (Index).Element));
   function Constant_Reference (R : aliased Ring; Position : Cursor)
      return Constant_Reference_Type is
      ((Element => R.Bounded.Constant_Reference.Constant_Reference
                     (Position.Index).Element));

   function Reference (R : aliased in out Ring; Index : Index_Type)
      return Reference_Type is
      ((Element => R.Bounded.Reference.Reference (Index).Element));
   function Reference (R : aliased in out Ring; Position : Cursor)
      return Reference_Type is
      ((Element => R.Bounded.Reference.Reference (Position.Index).Element));

   overriding function First (Object : Iterator) return Cursor is
      (Object.Container.First);
   overriding function Last (Object : Iterator) return Cursor is
      (Object.Container.Last);
   overriding function Next (Object : Iterator; Position : Cursor)
      return Cursor is (Next (Position));
   overriding function Previous (Object : Iterator; Position : Cursor)
      return Cursor is (Previous (Position));

   function Iterate (R : Ring)
      return Ring_Iterator_Interfaces.Reversible_Iterator'Class
      is (Iterator'(Container => R'Unrestricted_Access));

   overriding function "=" (Left, Right : Ring) return Boolean is
   begin
      --  Special check for this to avoid Holder.Is_Empty checks later
      if Left.Is_Empty and then Right.Is_Empty then
         return True;
      elsif Left.Is_Empty or else Right.Is_Empty then
         return False;
      else
         return Left.Bounded = Right.Bounded;
      end if;
   end "=";

   function Capacity (R : Ring) return Count_Type is
      (if R.Bounded.Is_Empty
         then 0
         else R.Bounded.Constant_Reference.Capacity);
   function Length (R : Ring) return Count_Type is
      (if R.Bounded.Is_Empty then 0 else R.Bounded.Constant_Reference.Length);
   function Is_Empty (R : Ring) return Boolean is (R.Length = 0);

   procedure Clear (R : in out Ring) is
   begin
      if not R.Bounded.Is_Empty then
         R.Bounded.Clear;
      end if;
   end Clear;

   procedure Reserve_Capacity (R : in out Ring; Capacity : Count_Type) is
   begin
      if R.Bounded.Is_Empty then
         R.Bounded.Replace_Element (Bounded_Rings.Empty (Capacity));
      elsif R.Capacity < Capacity then
         declare
            New_Capacity : constant Count_Type :=
               Count_Type'Max (Capacity, R.Capacity * 2);
            New_Holder : Holder :=
              To_Holder (Bounded_Rings.Empty (New_Capacity));
         begin
            Bounded_Rings.Move
               (Target => New_Holder.Reference, Source => R.Bounded.Reference);
            R.Bounded.Swap (New_Holder);
         end;
      end if;
   end Reserve_Capacity;

   procedure Assign (Target : in out Ring; Source : Ring) is
   begin
      if Target'Has_Same_Storage (Source) then
         return;
      end if;
      Target.Reserve_Capacity (Source.Length);
      Target.Clear;
      for E of Source loop
         Target.Append (E);
      end loop;
   end Assign;

   function Copy (Source : Ring; Capacity : Count_Type := 0) return Ring is
      Result : Ring :=
         Empty (if Capacity = 0 then Source.Length else Capacity);
   begin
      for E of Source loop
         Result.Append (E);
      end loop;
      return Result;
   end Copy;

   procedure Move (Target, Source : in out Ring) is
   begin
      Target.Bounded.Move (Source.Bounded);
   end Move;

   function Element (R : Ring; I : Index_Type) return Element_Type is
      (Bounded_Rings.Element (R.Bounded.Constant_Reference, I));

   procedure Replace_Element
      (R : in out Ring; I : Index_Type; E : Element_Type)
   is
   begin
      R.Bounded.Reference.Replace_Element (I, E);
   end Replace_Element;

   procedure Append (R : in out Ring; E : Element_Type) is
   begin
      R.Reserve_Capacity (R.Length + 1);
      R.Bounded.Reference.Append (E);
   end Append;

   function Last_Index (R : Ring) return Extended_Index is
      (R.First_Index + Extended_Index'Base (R.Length) - 1);
   function Last_Element (R : Ring) return Element_Type is
      (R.Element (R.Last_Index));

   procedure Delete_Last (R : in out Ring) is
   begin
      R.Bounded.Reference.Delete_Last;
   end Delete_Last;

   procedure Prepend (R : in out Ring; E : Element_Type) is
   begin
      R.Reserve_Capacity (R.Length + 1);
      R.Bounded.Reference.Prepend (E);
   end Prepend;

   function First_Index (R : Ring) return Index_Type is (Index_Type'First);
   function First_Element (R : Ring) return Element_Type is
      (R.Element (R.First_Index));

   procedure Delete_First (R : in out Ring) is
   begin
      R.Bounded.Reference.Delete_First;
   end Delete_First;
end Rings.Unbounded;
