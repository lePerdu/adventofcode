package body Rings.Bounded is
   function Empty (Capacity : Count_Type) return Ring is
      ((Capacity => Capacity, others => <>));
   function Length (R : Ring) return Count_Type is (R.Count);
   function Is_Empty (R : Ring) return Boolean is (R.Count = 0);

   function To_Data_Index (R : Ring; I : Index_Type) return Count_Type is
      (R.Data'First +
         (R.Offset + Count_Type (I - Index_Type'First)) mod R.Capacity);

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
      ((Element => R.Data (To_Data_Index (R, Index))'Access));
   function Constant_Reference (R : aliased Ring; Position : Cursor)
      return Constant_Reference_Type is
      ((Element => R.Data (To_Data_Index (R, Position.Index))'Access));

   function Reference (R : aliased in out Ring; Index : Index_Type)
      return Reference_Type is
      ((Element => R.Data (To_Data_Index (R, Index))'Access));
   function Reference (R : aliased in out Ring; Position : Cursor)
      return Reference_Type is
      ((Element => R.Data (To_Data_Index (R, Position.Index))'Access));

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
      if Left.Count /= Right.Count then
         return False;
      end if;
      for I in Left.First_Index .. Left.Last_Index loop
         if Left.Element (I) /= Right.Element (I) then
            return False;
         end if;
      end loop;
      return True;
   end "=";

   procedure Clear (R : in out Ring) is
   begin
      R.Offset := 0;
      R.Count := 0;
   end Clear;

   procedure Assign (Target : in out Ring; Source : Ring) is
   begin
      if Target'Has_Same_Storage (Source) then
         return;
      end if;
      Target.Clear;
      for E of Source loop
         Target.Append (E);
      end loop;
   end Assign;

   function Copy (Source : Ring; Capacity : Count_Type := 0) return Ring is
      Result : Ring :=
         Empty (if Capacity = 0 then Source.Capacity else Capacity);
   begin
      for E of Source loop
         Result.Append (E);
      end loop;
      return Result;
   end Copy;

   procedure Move (Target, Source : in out Ring) is
   begin
      if Target'Has_Same_Storage (Source) then
         return;
      end if;
      --  TODO: Is there anything special to do here?
      Assign (Target, Source);
      Source.Clear;
   end Move;

   function Element (R : Ring; I : Index_Type) return Element_Type is
      (R.Data (To_Data_Index (R, I)));

   procedure Replace_Element
      (R : in out Ring; I : Index_Type; E : Element_Type)
   is
   begin
      R.Data (To_Data_Index (R, I)) := E;
   end Replace_Element;

   function First_Index (R : Ring) return Index_Type is (Index_Type'First);
   function First_Element (R : Ring) return Element_Type is
      (R.Element (R.First_Index));

   procedure Prepend (R : in out Ring; E : Element_Type) is
   begin
      R.Offset := (R.Capacity + R.Offset - 1) mod R.Capacity;
      R.Count := R.Count + 1;
      R.Replace_Element (R.First_Index, E);
   end Prepend;

   procedure Delete_First (R : in out Ring) is
   begin
      R.Offset := (R.Offset + 1) mod R.Capacity;
      R.Count := R.Count - 1;
   end Delete_First;

   function Last_Index (R : Ring) return Extended_Index is
      (R.First_Index + Extended_Index'Base (R.Count) - 1);

   function Last_Element (R : Ring) return Element_Type is
      (R.Element (R.Last_Index));

   procedure Append (R : in out Ring; E : Element_Type) is
   begin
      R.Count := R.Count + 1;
      Replace_Element (R, R.Last_Index, E);
   end Append;

   procedure Delete_Last (R : in out Ring) is
   begin
      R.Count := R.Count - 1;
   end Delete_Last;
end Rings.Bounded;
