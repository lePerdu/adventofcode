package body Rings.Bounded is
   function Empty (Capacity : Count_Type) return Ring is
      ((Capacity => Capacity, others => <>));
   function Length (R : Ring) return Count_Type is (R.Count);
   function Is_Empty (R : Ring) return Boolean is (R.Count = 0);

   function To_Data_Index (R : Ring; I : Index_Type) return Count_Type is
      (R.Data'First +
         (R.Offset + Count_Type (I - Index_Type'First)) mod R.Capacity);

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
      for I in Source.First_Index .. Source.Last_Index loop
         Target.Append (Source.Element (I));
      end loop;
   end Assign;

   function Copy (Source : Ring; Capacity : Count_Type := 0) return Ring is
      Result : Ring :=
         Empty (if Capacity = 0 then Source.Capacity else Capacity);
   begin
      for I in Source.First_Index .. Source.Last_Index loop
         Result.Append (Source.Element (I));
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
