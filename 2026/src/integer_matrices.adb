package body Integer_Matrices is
   procedure Gaussian_Elimination (M : in out Matrix) is
      Constraint_Cursor : Constraint_Index := M'First (1);

      --  TODO: Move to util package?
      function GCD (A, B : Element_Type) return Element_Type is
         X : Element_Type := abs A;
         Y : Element_Type := abs B;
         Tmp : Element_Type;
      begin
         while Y /= 0 loop
            Tmp := X;
            X := Y;
            Y := Tmp mod Y;
         end loop;
         return X;
      end GCD;

      function Find_Constraint_With_Var (Var : Variable_Index)
         return Natural is
      begin
         for C in Constraint_Cursor .. M'Last (1) loop
            if M (C, Var) /= 0 then
               return Natural (C);
            end if;
         end loop;
         return 0;
      end Find_Constraint_With_Var;

      procedure Swap_Row (Other : Constraint_Index) is
         Tmp : Element_Type;
      begin
         if Other = Constraint_Cursor then
            return;
         end if;
         for Var in M'Range (2) loop
            Tmp := M (Constraint_Cursor, Var);
            M (Constraint_Cursor, Var) := M (Other, Var);
            M (Other, Var) := Tmp;
         end loop;
      end Swap_Row;

      procedure Eliminate (Var : Variable_Index; Other : Constraint_Index) is
         This_Factor : constant Element_Type := M (Other, Var);
         Other_Factor : constant Element_Type := M (Constraint_Cursor, Var);
         Common_Factor : constant Element_Type :=
            GCD (This_Factor, Other_Factor);
      begin
         if This_Factor = 0 then
            return;
         end if;
         for V in M'Range (2) loop
            M (Other, V) :=
               Other_Factor / Common_Factor * M (Other, V)
               - This_Factor / Common_Factor * M (Constraint_Cursor, V);
         end loop;
      end Eliminate;
   begin
      for Var in M'First (2) .. M'Last (2) - 1 loop
         declare
            This_Constraint : constant Natural :=
               Find_Constraint_With_Var (Var);
         begin
            if This_Constraint = 0 then
               goto Skip;
            end if;

            Swap_Row (Constraint_Index (This_Constraint));
            for Other in M'Range (1) loop
               if Other /= Constraint_Cursor then
                  Eliminate (Var, Other);
               end if;
            end loop;
            Constraint_Cursor := Constraint_Cursor + 1;
            <<Skip>>
         end;
      end loop;
   end Gaussian_Elimination;

   function Get_Solved (M : Matrix) return Solution_Array is
      Constant_Index : constant Variable_Index := M'Last (2);

      --  TODO: Leave Value uninitialized
      Solutions : Solution_Array (1 .. M'Last (2) - 1) :=
         [others => (State => Unbound, Value => 0)];

      function Solved_Var (C : Constraint_Index) return Variable_Index is
      begin
         for V in M'First (2) .. M'Last (2) - 1 loop
            if M (C, V) /= 0 then
               for Other in V + 1 .. M'Last (2) - 1 loop
                  if M (C, Other) /= 0 then
                     return Constant_Index;
                  end if;
               end loop;
               return V;
            end if;
         end loop;
         return Constant_Index;
      end Solved_Var;

      procedure Solve (C_Index : Constraint_Index) is
         Lead_Var : constant Variable_Index := Solved_Var (C_Index);
         Lead_Val : constant Element_Type := M (C_Index, Lead_Var);
         Const_Val : constant Element_Type := M (C_Index, Constant_Index);
      begin
         if Lead_Var = Constant_Index then
            return;
         end if;
         --  Means Guassian elimination was not correct
         pragma Assert (Solutions (Lead_Var).State = Unbound);

         Solutions (Lead_Var).Value := Const_Val / Lead_Val;
         if Solutions (Lead_Var).Value * Lead_Val = Const_Val then
            Solutions (Lead_Var).State := Solved;
         else
            Solutions (Lead_Var).State := Non_Integral;
         end if;
      end Solve;
   begin
      for C in M'Range (1) loop
         Solve (C);
      end loop;
      return Solutions;
   end Get_Solved;
end Integer_Matrices;
