with Ada.Containers.Indefinite_Vectors;
with Ada.Text_IO; use Ada.Text_IO;

procedure Day4 is
   type Barcode_Color is
      (Unknown, Red, Orange, Yellow, Green, Blue, Violet);
   type Barcode is array (Positive range <>) of Barcode_Color;

   package Vectors is new Ada.Containers.Indefinite_Vectors
      (Index_Type => Positive, Element_Type => Barcode);

   Barcodes : Vectors.Vector;

   function From_Char (C : Character) return Barcode_Color is
   begin
      case C is
         when '?' => return Unknown;
         when 'r' => return Red;
         when 'o' => return Orange;
         when 'y' => return Yellow;
         when 'g' => return Green;
         when 'b' => return Blue;
         when 'v' => return Violet;
         when others => raise
            Constraint_Error with "Invalid barcode character: " & C;
      end case;
   end From_Char;

   procedure Read_Input (File_Name : String) is
      F : File_Type;
   begin
      Open (F, In_File, File_Name);
      while not End_Of_File (F) loop
         declare
            Line : constant String := Get_Line (F);
            --  TODO: Allocate this directly in the vector to avoid copying?
            Colors : Barcode (Line'Range);
         begin
            for I in Line'Range loop
               Colors (I) := From_Char (Line (I));
            end loop;
            Barcodes.Append (Colors);
         end;
      end loop;
      Close (F);
   end Read_Input;

   function Can_Match_Len (BC : Barcode; Len : Positive)
      return Boolean
   is
      function Matches_Rest (Index : Positive) return Boolean is
         Constraint : Barcode_Color := Unknown;
         I : Positive := Index;
      begin
         while I <= BC'Last loop
            if Constraint = Unknown then
               Constraint := BC (I);
            elsif BC (I) /= Unknown and then
               Constraint /= BC (I)
            then
               return False;
            end if;
            I := I + Len;
         end loop;
         return True;
      end Matches_Rest;
   begin
      for I in 1 .. Len loop
         if not Matches_Rest (I) then
            return False;
         end if;
      end loop;
      return True;
   end Can_Match_Len;

   function Min_Instructions (BC : Barcode) return Positive is
   begin
      for Len in 1 .. BC'Length loop
         if Can_Match_Len (BC, Len) then
            return Len;
         end if;
      end loop;
      --  Should always at least find a match at Barcode'Length
      raise Program_Error with "No matching instructions found";
   end Min_Instructions;

   function Part_1 return Natural is
      Total : Natural := 0;
   begin
      for Barcode of Barcodes loop
         Total := Total + Min_Instructions (Barcode);
      end loop;
      return Total;
   end Part_1;

   function Part_2 return Natural is
      function Join_Barcodes return Barcode is
         Total_Length : Natural := 0;
         I : Positive := 1;
      begin
         for Barcode of Barcodes loop
            Total_Length := Total_Length + Barcode'Length;
         end loop;
         return Result : Barcode (1 .. Total_Length) do
            for Barcode of Barcodes loop
               for E of Barcode loop
                  Result (I) := E;
                  I := I + 1;
               end loop;
            end loop;
         end return;
      end Join_Barcodes;
      Complete_Barcode : constant Barcode := Join_Barcodes;
   begin
      return Min_Instructions (Complete_Barcode);
   end Part_2;
begin
   Read_Input ("input/day4.txt");

   Put_Line ("Part 1:" & Part_1'Image);
   Put_Line ("Part 2:" & Part_2'Image);
end Day4;
