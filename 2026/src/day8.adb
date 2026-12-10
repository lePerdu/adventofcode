with Ada.Strings.Fixed;
with Ada.Strings.Unbounded;
with Ada.Text_IO; use Ada.Text_IO;

procedure Day8 is
   --  TODO: Use Unbounded_String, access String, or discriminant?
   --  type Input (Seed : String) is record
   --     Start, Length : Natural;
   --  end record;

   --  type Input is record
   --     Seed : Unbounded_String;
   --     Start, Length : Natural;
   --  end record;

   type Seed_String is access constant String;
   type Password_Parameters is record
      Seed : Seed_String;
      Start, Length : Positive;
   end record;

   function Check_And_Trim_Prefix (S, Prefix : String) return String is
   begin
      if Ada.Strings.Fixed.Head (S, Prefix'Length) = Prefix then
         return S (S'First + Prefix'Length .. S'Last);
      else
         raise Constraint_Error with "Prefix not matched: " & Prefix;
      end if;
   end Check_And_Trim_Prefix;

   function Read_Input (File_Name : String) return Password_Parameters is
      F : File_Type;
      Result : Password_Parameters;
   begin
      Open (F, In_File, File_Name);
      declare
         Seed_Line : constant String := Get_Line (F);
         Start_Line : constant String := Get_Line (F);
         Length_Line : constant String := Get_Line (F);
      begin
         Result.Seed :=
            new String'(Check_And_Trim_Prefix (Seed_Line, "Seed: "));
         Result.Start := Positive'Value
            (Check_And_Trim_Prefix (Start_Line, "Password start: "));
         Result.Length := Positive'Value
            (Check_And_Trim_Prefix (Length_Line, "Password length: "));
      end;
      Close (F);
      return Result;
   end Read_Input;

   Input : constant Password_Parameters :=
      Read_Input ("input/day8.txt");

   function Part_1 return String is
      Password_Start : constant Positive := Input.Start;
      Password_End : constant Positive := Password_Start + Input.Length;

      use Ada.Strings.Unbounded;

      Contents : Unbounded_String := To_Unbounded_String (Input.Seed.all);

      Step : Positive := 1;
   begin
      while Length (Contents) < Password_End loop
         for I in reverse Step .. Step + Step - 1 loop
            Append (Contents, Element (Contents, I));
         end loop;
         Step := Step + 1;
      end loop;
      return Slice (Contents, Password_Start, Password_End);
   end Part_1;

   function Part_2 return String is
      Offset : constant Long_Integer := 100000000000000;
   begin
      return "";
   end Part_2;
begin
   Put_Line ("Seed: " & Input.Seed.all);
   Put_Line ("Password start: " & Input.Start'Image);
   Put_Line ("Password length: " & Input.Length'Image);

   Put_Line ("Part 1: " & Part_1);
   Put_Line ("Part 2: " & Part_2);
end Day8;
