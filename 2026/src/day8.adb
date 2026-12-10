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
      Password_First : constant Positive := Input.Start;
      Password_Last : constant Positive := Password_First + Input.Length - 1;

      use Ada.Strings.Unbounded;

      Contents : Unbounded_String := To_Unbounded_String (Input.Seed.all);

      Step : Positive := 1;
   begin
      while Length (Contents) < Password_Last loop
         for I in reverse Step .. Step + Step - 1 loop
            Append (Contents, Element (Contents, I));
         end loop;
         Step := Step + 1;
      end loop;
      return Slice (Contents, Password_First, Password_Last);
   end Part_1;

   function Part_2 return String is
      Password_Length : constant Positive := Input.Length;

      Offset : constant Long_Integer := 100000000000000;
      Password_First : constant Long_Integer :=
         Long_Integer (Input.Start) + Offset;

      Seed_Length : constant Long_Integer :=
         Long_Integer (Input.Seed.all'Length);

      function Sqrt (N : Long_Integer) return Long_Integer
         is (if N = 0 then 0
             else
               (declare
                  Estimate : constant Long_Integer := 2 * Sqrt (N / 4);
                begin (if N < (Estimate + 1) ** 2
                  then Estimate
                  else Estimate + 1)))
         with Pre => (N >= 0),
            Post => (Sqrt'Result ** 2 <= N and then
                     N < (Sqrt'Result + 1) ** 2);

      function Triangle_Number (N : Long_Integer) return Long_Integer
         is (N * (N + 1) / 2);

      function Triangle_Index_Of (T : Long_Integer) return Long_Integer
         is ((Sqrt (8 * (T - 1) + 1) - 1) / 2 + 1)
         with
            Pre => (T > 0),
            Post =>
               (Triangle_Number (Triangle_Index_Of'Result - 1) < T and then
                T <= Triangle_Number (Triangle_Index_Of'Result));

      function Source_Index (N : Long_Integer) return Long_Integer
         is (if N <= Seed_Length
             then N
             else
               (declare
                  I : constant Long_Integer := N - Seed_Length;
                  K : constant Long_Integer := Triangle_Index_Of (I);
                begin (K + Triangle_Number (K) - I)))
         with
            Pre => (N > 0),
            Post => (1 <= Source_Index'Result and then
                     Source_Index'Result < N);

      function Base_Index (N : Long_Integer) return Positive
         with
            Pre => (N > 0),
            Post => (Base_Index'Result in 1 .. Input.Seed.all'Length)
      is
         I : Long_Integer := N;
      begin
         while I > Seed_Length loop
            I := Source_Index (I);
         end loop;
         return Positive (I);
      end Base_Index;

      function Seed_Index (N : Long_Integer) return Positive is
         (Input.Seed.all'First + Base_Index (N) - 1);

      Result : String (1 .. Password_Length);
   begin
      for I in 0 .. Password_Length - 1 loop
         Result (Result'First + I) :=
            Input.Seed (Seed_Index (Password_First + Long_Integer (I)));
      end loop;
      return Result;
   end Part_2;
begin
   Put_Line ("Part 1: " & Part_1);
   Put_Line ("Part 2: " & Part_2);
end Day8;
