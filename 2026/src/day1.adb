with Ada.Containers.Generic_Sort;
with Ada.Text_IO; use Ada.Text_IO;

procedure Day1 is
   type Item_ID is range 1 .. 999;

   type Count_Arr is array (Item_ID) of Natural;
   type ID_Arr is array (Item_ID) of Item_ID;

   --  At every I, Counts (I) is the count for ID_Order (I)
   Counts : Count_Arr := [others => 0];
   ID_Order : ID_Arr := [for I in Item_ID => I];

   function Count_Before (Left, Right : Item_ID) return Boolean is
       (Counts (Left) < Counts (Right));

   procedure Swap_Count_And_Order (Left, Right : Item_ID) is
      Temp_Count : constant Natural := Counts (Left);
      Temp_ID : constant Item_ID := ID_Order (Left);
   begin
      Counts (Left) := Counts (Right);
      Counts (Right) := Temp_Count;

      ID_Order (Left) := ID_Order (Right);
      ID_Order (Right) := Temp_ID;
   end Swap_Count_And_Order;

   procedure Sort_Counts is new Ada.Containers.Generic_Sort
     (Item_ID, Count_Before, Swap_Count_And_Order);

   procedure Read_Input (File_Path : String) is
      F : File_Type;
      ID : Item_ID;
   begin
      Open (F, In_File, File_Path);
      while not End_Of_File (F) loop
         ID := Item_ID'Value (Get_Line (F));
         Counts (ID) := Counts (ID) + 1;
      end loop;
      Close (F);
   end Read_Input;

   function Part_1 return Natural is (
      Natural (ID_Order (ID_Order'Last)) *
      Natural (ID_Order (ID_Order'Last - 1)) *
      Natural (ID_Order (ID_Order'Last - 2))
   );

   function Part_2 return Natural is
      Least_Common_Index : Item_ID;
   begin
      --  Make sure Least_Common_Index will be found
      pragma Assert (Counts (Counts'Last - 2) > 0);
      for I in Counts'Range loop
         if Counts (I) > 0 then
            Least_Common_Index := I;
            exit;
         end if;
      end loop;

      pragma Assert (Least_Common_Index + 2 <= ID_Order'Last);
      return
        Natural (ID_Order (Least_Common_Index)) *
        Natural (ID_Order (Least_Common_Index + 1)) *
        Natural (ID_Order (Least_Common_Index + 2));
   end Part_2;
begin
   Read_Input ("input/day1.txt");
   Sort_Counts (Item_ID'First, Item_ID'Last);

   Put_Line ("Part 1:" & Part_1'Image);
   Put_Line ("Part 2:" & Part_2'Image);
end Day1;
