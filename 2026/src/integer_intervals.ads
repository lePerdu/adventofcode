with Ada.Strings.Text_Buffers;
generic
   type Element_Type is range <>;
package Integer_Intervals is
   type Interval is private;

   Empty_Interval : constant Interval;
   Full_Interval : constant Interval;

   function Singleton (V : Element_Type) return Interval;
   function Closed (First, Last : Element_Type) return Interval
      with
         Pre => First <= Last,
         Post => Is_Closed (Closed'Result);
   function Is_Closed (I : Interval) return Boolean;
   function Is_Empty (I : Interval) return Boolean;

   function Has_First (I : Interval) return Boolean;
   function Has_Last (I : Interval) return Boolean;

   function First (I : Interval) return Element_Type
      with Pre => Has_First (I) or else raise Constraint_Error;
   function Last (I : Interval) return Element_Type
      with Pre => Has_Last (I) or else raise Constraint_Error;

   function Contains (I : Interval; V : Element_Type) return Boolean;

   function Contains (Outer, Inner : Interval) return Boolean;

   overriding function "=" (Left, Right : Interval) return Boolean;

   function "+" (Left : Interval; Right : Element_Type) return Interval;
   function "+" (Left : Element_Type; Right : Interval) return Interval;

   function "-" (Left : Interval) return Interval;
   function "-" (Left : Interval; Right : Element_Type) return Interval;
   function "-" (Left : Element_Type; Right : Interval) return Interval;

   --  Before and After aren't defined as operator overloads since they don't
   --  obey the principle: not (A < B) and not (A > B) <=> A = B

   function Is_Before (Ival : Interval; Comparator : Element_Type)
      return Boolean;
   function Is_After (Ival : Interval; Comparator : Element_Type)
      return Boolean;
   function Is_Before (Left, Right : Interval) return Boolean;
   function Is_After  (Left, Right : Interval) return Boolean;

   function Is_Disjoint (A, B : Interval) return Boolean;

   function Intersection (A, B : Interval) return Interval
      with
         Post => Is_Empty (Intersection'Result) or else
            (Contains (A, Intersection'Result) and then
             Contains (B, Intersection'Result));

   --  TODO: Better name
   procedure Merge
      (A, B : Interval; Before, Common, After : out Interval);

   --  TODO: Better name
   type Membership is (Include_Before, Include_After);

   --  TODO: Better name
   procedure Split
      (Base : Interval; Point : Element_Type; Test : Membership;
       Before, After : out Interval)
      with
         Pre => (case Test is
            when Include_Before => Point < Element_Type'Last,
            when Include_After  => Point > Element_Type'First),
         Post =>
            (Is_Empty (Before) or else Contains (Base, Before))
            and then
            (Is_Empty (After) or else Contains (Base, After));
private
   type Interval is record
      First, Last : Element_Type;
      Has_First, Has_Last : Boolean;
   end record with Put_Image => Put_Image;

   procedure Put_Image
      (S : in out Ada.Strings.Text_Buffers.Root_Buffer_Type'Class;
       I : Interval);

   No_First : constant Element_Type := Element_Type'First;
   No_Last  : constant Element_Type := Element_Type'Last;

   Empty_Interval : constant Interval :=
      (First => Element_Type'Last, Last => Element_Type'First, others => True);
   Full_Interval : constant Interval :=
      (First => No_First, Last => No_Last, others => False);
end Integer_Intervals;
