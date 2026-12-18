with Ada.Strings.Fixed;
package body Integer_Intervals is
   function Singleton (V : Element_Type) return Interval is
      (First => V, Last => V, others => True);
   function Closed (First, Last : Element_Type) return Interval is
      (First => First, Last => Last, others => True);
   function Is_Empty (I : Interval) return Boolean is
      (I.Has_First and then I.Has_Last and then I.First > I.Last);
   function Is_Closed (I : Interval) return Boolean is
      (I.Has_First and then I.Has_Last);

   function Has_First (I : Interval) return Boolean is (I.Has_First);
   function Has_Last (I : Interval) return Boolean is (I.Has_Last);

   function First (I : Interval) return Element_Type is (I.First);
   function Last (I : Interval) return Element_Type is (I.Last);

   function Contains (I : Interval; V : Element_Type) return Boolean is
      ((not I.Has_First or else I.First <= V) and then
         (not I.Has_Last  or else V <= I.Last));

   function Contains (Outer, Inner : Interval) return Boolean is
      (not Is_Empty (Inner)
         and then (not Outer.Has_First or else
            (Inner.Has_First and then Outer.First <= Inner.First))
         and then (not Outer.Has_Last or else
            (Inner.Has_Last and then Inner.Last <= Outer.Last)));

   overriding function "=" (Left, Right : Interval) return Boolean is
      ((Is_Empty (Left) and then Is_Empty (Right))
       or else
       ( --  First =
         ((Left.Has_First and then Right.Has_First
            and then Left.First = Right.First)
          or else (not Left.Has_First and then not Right.Has_First))
         and then
         --  Last =
         ((Left.Has_Last and then Right.Has_Last
            and then Left.Last = Right.Last)
          or else (not Left.Has_Last and then not Right.Has_Last))));

   function "+" (Left : Interval; Right : Element_Type) return Interval is
      ((First => (if Left.Has_First then Left.First + Right else No_First),
        Last  => (if Left.Has_Last  then Left.Last  + Right else No_Last),
        Has_First => Left.Has_First,
        Has_Last  => Left.Has_Last));
   function "+" (Left : Element_Type; Right : Interval) return Interval is
      (Right + Left);

   function "-" (Left : Interval) return Interval is
      ((First => (if Left.Has_Last  then -Left.Last  else No_First),
        Last  => (if Left.Has_First then -Left.First else No_Last),
        Has_First => Left.Has_Last,
        Has_Last  => Left.Has_First));

   function "-" (Left : Interval; Right : Element_Type) return Interval is
      ((First => (if Left.Has_First then Left.First - Right else No_First),
        Last  => (if Left.Has_Last  then Left.Last  - Right else No_Last),
        Has_First => Left.Has_First,
        Has_Last  => Left.Has_Last));

   function "-" (Left : Element_Type; Right : Interval) return Interval is
      (-Right + Left);

   function Is_Before (Ival : Interval; Comparator : Element_Type)
      return Boolean is (Ival.Has_Last and then Ival.Last < Comparator);

   function Is_After (Ival : Interval; Comparator : Element_Type)
      return Boolean is (Ival.Has_First and then Comparator < Ival.First);

   function Is_Before (Left, Right : Interval) return Boolean is
      (Left.Has_Last and then Right.Has_First and then
         Left.Last < Right.First);
   function Is_After (Left, Right : Interval) return Boolean is
      (Is_Before (Left => Right, Right => Left));

   function Is_Disjoint (A, B : Interval) return Boolean is
      (Is_Before (A, B) or else Is_After (B, A));

   function Intersection (A, B : Interval) return Interval is
      Result : Interval;
   begin
      if A.Has_First and then B.Has_First then
         Result.First := Element_Type'Max (A.First, B.First);
         Result.Has_First := True;
      elsif A.Has_First then
         Result.First := A.First;
         Result.Has_First := True;
      elsif B.Has_First then
         Result.First := B.First;
         Result.Has_First := True;
      else
         Result.First := No_First;
         Result.Has_First := False;
      end if;

      if A.Has_Last and then B.Has_Last then
         Result.Last := Element_Type'Min (A.Last, B.Last);
         Result.Has_Last := True;
      elsif A.Has_Last then
         Result.Last := A.Last;
         Result.Has_Last := True;
      elsif B.Has_Last then
         Result.Last := B.Last;
         Result.Has_Last := True;
      else
         Result.Last := No_Last;
         Result.Has_Last := False;
      end if;

      return Result;
   end Intersection;

   procedure Merge
      (A, B : Interval; Before, Common, After : out Interval)
   is
   begin
      Common := Intersection (A, B);
      if Is_Empty (Common) then
         if Is_Before (A, B) then
            Before := A;
            After := B;
         elsif Is_Before (B, A) then
            Before := B;
            After := A;
         else
            raise Program_Error;
         end if;
      else
         if A.Has_First and then B.Has_First then
            if A.First = B.First then
               Before := Empty_Interval;
            else
               Before := Closed
                  (Element_Type'Min (A.First, B.First),
                   Element_Type'Max (A.First, B.First) - 1);
            end if;
         elsif A.Has_First then
            Before := (First => No_First, Has_First => False,
                       Last => A.First - 1, Has_Last => True);
         elsif B.Has_First then
            Before := (First => No_First, Has_First => False,
                       Last => B.First - 1, Has_Last => True);
         else
            Before := Empty_Interval;
         end if;

         if A.Has_Last and then B.Has_Last then
            if A.Last = B.Last then
               After := Empty_Interval;
            else
               After := Closed
                  (Element_Type'Min (A.Last, B.Last) + 1,
                   Element_Type'Max (A.Last, B.Last));
            end if;
         elsif A.Has_Last then
            After := (Last => No_Last, Has_Last => False,
                      First => A.Last + 1, Has_First => True);
         elsif B.Has_Last then
            After := (Last => No_Last, Has_Last => False,
                      First => B.Last + 1, Has_First => True);
         else
            After := Empty_Interval;
         end if;
      end if;
   end Merge;

   procedure Split
      (Base : Interval; Point : Element_Type; Test : Membership;
       Before, After : out Interval)
   is
      Point_Before, Point_After : Element_Type;
   begin
      case Test is
         when Include_Before =>
            Point_Before := Point;
            Point_After := Point + 1;
         when Include_After =>
            Point_Before := Point - 1;
            Point_After := Point;
      end case;
      Before :=
         (First => Base.First,
         Has_First => Base.Has_First,
         Last => Element_Type'Min (Base.Last, Point_Before),
         Has_Last => True);
      After :=
         (First => Element_Type'Max (Base.First, Point_After),
         Has_First => True,
         Last => Base.Last,
         Has_Last => Base.Has_Last);
   end Split;

   procedure Put_Image
      (S : in out Ada.Strings.Text_Buffers.Root_Buffer_Type'Class;
       I : Interval)
   is
      use Ada.Strings;
      use Ada.Strings.Fixed;
   begin
      if Has_First (I) then
         S.Put ('(' & Trim (First (I)'Image, Left) & " .. ");
      else
         S.Put ("(-inf .. ");
      end if;
      if Has_Last (I) then
         S.Put (Trim (Last (I)'Image, Left) & ')');
      else
         S.Put ("+inf)");
      end if;
   end Put_Image;
end Integer_Intervals;
