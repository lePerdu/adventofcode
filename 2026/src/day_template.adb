with Ada.Text_IO; use Ada.Text_IO;

procedure Day_Template is
   procedure Read_Input (File_Name : String) is
      F : File_Type;
   begin
      Open (F, In_File, File_Name);
      Close (F);
   end Read_Input;

   function Part_1 return Natural is (0);

   function Part_2 return Natural is (0);
begin
   Read_Input ("input/dayTemplate.txt");

   Put_Line ("Part 1:" & Part_1'Image);
   Put_Line ("Part 2:" & Part_2'Image);
end Day_Template;
