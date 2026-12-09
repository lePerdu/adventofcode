with Ada.Strings;
with Ada.Strings.Fixed;
with Ada.Strings.Maps;
with Ada.Containers;
with Ada.Containers.Hashed_Sets;
with Ada.Containers.Vectors;
with Ada.Text_IO; use Ada.Text_IO;

procedure Day5 is
   type Dec_Digit is range 0 .. 9;

   type Button_Kind is
      (Append, Multiply, Divide, Replace, Octal, Backspace);
   type Button (Kind : Button_Kind := Backspace) is record
      case Kind is
         when Append => Digit : Dec_Digit;
         --  TODO: Just store digit? The problem description uses the example
         --  `[*11]` but the real input just uses digits for all buttons.
         when Multiply | Divide => Scalar : Natural;
         when Replace => From, To : Dec_Digit;
         when Octal | Backspace => null;
      end case;
   end record;

   package Vectors is new Ada.Containers.Vectors
      (Index_Type => Positive, Element_Type => Button);
   Buttons : Vectors.Vector;

   Parse_Error : exception;

   function Parse_Button (Text : String) return Button is
      Inner : constant String := Text (Text'First + 1 .. Text'Last - 1);
   begin
      if Text (Text'First) /= '[' or else Text (Text'Last) /= ']' then
         raise Parse_Error with "Button text must be enclosed in brackets";
      end if;
      if Inner'Length = 0 then
         raise Parse_Error with "Button text must not be empty";
      end if;

      if Inner = "oct" then
         return (Kind => Octal);
      elsif Inner = "bksp" then
         return (Kind => Backspace);
      elsif Inner (Inner'First) = '*' then
         return
            (Kind => Multiply,
             Scalar => Natural'Value (Inner (Inner'First + 1 .. Inner'Last)));
      elsif Inner (Inner'First) = '/' then
         return
            (Kind => Divide,
             Scalar => Natural'Value (Inner (Inner'First + 1 .. Inner'Last)));
      else
         declare
            Arrow_Index : constant Natural :=
               Ada.Strings.Fixed.Index (Inner, "->");
         begin
            if Arrow_Index = 0 then
               return (Kind => Append, Digit => Dec_Digit'Value (Inner));
            else
               return
                  (Kind => Replace,
                   From =>
                     Dec_Digit'Value (Inner (Inner'First .. Arrow_Index - 1)),
                   To =>
                     Dec_Digit'Value (Inner (Arrow_Index + 2 .. Inner'Last)));
            end if;
         end;
      end if;
   end Parse_Button;

   procedure Parse_Line (Line : String) is
      --  TODO: Removing parentheses breaks Zed syntax highlighting...
      Cursor : Positive := Line'First;
      First : Positive;
      Last : Natural;
      Blank_Set : constant Ada.Strings.Maps.Character_Set :=
         Ada.Strings.Maps.To_Set (Ada.Strings.Space);
   begin
      loop
         exit when Cursor > Line'Last;
         Ada.Strings.Fixed.Find_Token
            (Source => Line, Set => Blank_Set,
             From => Cursor, Test => Ada.Strings.Outside,
             First => First, Last => Last);
         exit when Last = 0;
         Cursor := Last + 1;

         Buttons.Append (Parse_Button (Line (First .. Last)));
      end loop;
   end Parse_Line;

   procedure Read_Input (File_Name : String) is
      F : File_Type;
   begin
      Open (F, In_File, File_Name);
      Parse_Line (Get_Line (F));
      Close (F);
   end Read_Input;

   type Microwave_Value is range 0 .. 9999;

   --  TODO: Is there a way around defining this?
   function Hash (V : Microwave_Value) return Ada.Containers.Hash_Type is
      (Ada.Containers.Hash_Type (V));

   package Value_Sets is new Ada.Containers.Hashed_Sets
      (Element_Type => Microwave_Value,
       Hash => Hash,
       Equivalent_Elements => "=");

   function Noop_If_Overflow (State : Microwave_Value; New_State : Natural)
      return Microwave_Value
   is
   begin
      if New_State <= Natural (Microwave_Value'Last) then
         return Microwave_Value (New_State);
      else
         return State;
      end if;
   end Noop_If_Overflow;

   function Replace_Digits (State : Microwave_Value; From, To : Dec_Digit)
      return Microwave_Value
   is
      Remainder : Microwave_Value := State;
      Factor : Natural := 1;
      Result : Microwave_Value := 0;
      Digit : Dec_Digit;
   begin
      if State = 0 and then From = 0 then
         return Microwave_Value (To);
      end if;

      while Remainder > 0 loop
         Digit := Dec_Digit (Remainder mod 10);
         if Digit = From then
            Digit := To;
         end if;
         Result := Result + Microwave_Value (Natural (Digit) * Factor);
         Factor := Factor * 10;
         Remainder := Remainder / 10;
      end loop;
      return Result;
   end Replace_Digits;

   function To_Octal_Digits (State : Microwave_Value) return Microwave_Value
   is
      Remainder : Microwave_Value := State;
      Factor : Natural := 1;
      Result : Natural := 0;
   begin
      while Remainder > 0 loop
         Result := Result + Natural (Remainder mod 8) * Factor;
         Factor := Factor * 10;
         Remainder := Remainder / 8;
      end loop;
      return Noop_If_Overflow (State, Result);
   end To_Octal_Digits;

   function Press_Button (State : Microwave_Value; B : Button)
      return Microwave_Value
   is
   begin
      case B.Kind is
         when Append => return
            Noop_If_Overflow (State, Natural (State) * 10 + Natural (B.Digit));
         when Multiply => return
            Noop_If_Overflow (State, Natural (State) * B.Scalar);
         when Divide => return State / Microwave_Value (B.Scalar);
         when Replace => return Replace_Digits (State, B.From, B.To);
         when Octal => return To_Octal_Digits (State);
         when Backspace => return State / 10;
      end case;
   end Press_Button;

   type Index_Array is array (Positive range <>) of Positive;

   function Press_Buttons (Button_Indicies : Index_Array)
      return Microwave_Value
   is
      State : Microwave_Value := 0;
   begin
      for I of Button_Indicies loop
         State := Press_Button (State, Buttons (I));
      end loop;
      return State;
   end Press_Buttons;

   function Part_1 return Natural is
      Indices : Index_Array (1 .. 3) := [others => 1];
      Len : Positive := 1;

      function Next_Permutation return Boolean is
      begin
         for I in 1 .. Len loop
            if Indices (I) = Buttons.Last_Index then
               Indices (I) := Buttons.First_Index;
            else
               Indices (I) := Indices (I) + 1;
               return True;
            end if;
         end loop;
         return False;
      end Next_Permutation;

      Seen : Value_Sets.Set;
      Cursor : Value_Sets.Cursor;
      Inserted : Boolean;

      Value : Microwave_Value;
      Result : Natural := 0;
   begin
      while Len <= 3 loop
         loop
            Value := Press_Buttons (Indices (1 .. Len));
            Seen.Insert (Value, Cursor, Inserted);
            if Inserted then
               Result := Result + Natural (Value);
            end if;
            exit when not Next_Permutation;
         end loop;
         Len := Len + 1;
      end loop;
      return Result;
   end Part_1;

   function Part_2 return Natural is
      package Value_Queues is new Ada.Containers.Vectors
         (Index_Type => Positive, Element_Type => Microwave_Value);

      Queue : Value_Queues.Vector;
      Seen : Value_Sets.Set;
      Result : Natural := 0;

      procedure Enqueue (V : Microwave_Value) is
         Cursor : Value_Sets.Cursor;
         Inserted : Boolean;
      begin
         Seen.Insert (V, Cursor, Inserted);
         if Inserted then
            Queue.Append (V);
            Result := Result + Natural (V);
         end if;
      end Enqueue;

      Value : Microwave_Value;
   begin
      Enqueue (0);
      while not Queue.Is_Empty loop
         Value := Queue.Last_Element;
         Queue.Delete_Last;
         for B of Buttons loop
            Enqueue (Press_Button (Value, B));
         end loop;
      end loop;
      return Result;
   end Part_2;
begin
   Read_Input ("input/day5.txt");

   Put_Line ("Part 1:" & Part_1'Image);
   Put_Line ("Part 2:" & Part_2'Image);
end Day5;
