with Ada.Containers.Hashed_Sets;
with Ada.Containers.Vectors;
with Ada.Numerics.Elementary_Functions;
with Ada.Strings.Fixed;
with Ada.Text_IO; use Ada.Text_IO;

procedure Day6 is
   type Light_ID is new Positive range 1 .. 2**16 - 1;

   type Connection is record
      From, To : Light_ID;
   end record;

   package Connection_Vectors is new Ada.Containers.Vectors
      (Index_Type => Positive, Element_Type => Connection);

   Parse_Error : exception;

   procedure Parse_Line
      (Connections : in out Connection_Vectors.Vector; Line : String)
   is
      Dash_Index : constant Natural := Ada.Strings.Fixed.Index (Line, "-");
      Comma_Index : Natural;
      Cursor : Positive;

      From : Light_ID;
   begin
      if Dash_Index = 0 then
         raise Parse_Error with "Missing '-'";
      end if;

      From := Light_ID'Value (Line (Line'First .. Dash_Index - 1));

      Cursor := Dash_Index + 1;
      loop
         Comma_Index := Ada.Strings.Fixed.Index (Line, ",", Cursor);
         if Comma_Index = 0 then
            Connections.Append (Connection'
               (From => From,
                To => Light_ID'Value (Line (Cursor .. Line'Last))));
            exit;
         end if;

         Connections.Append (Connection'
            (From => From,
             To => Light_ID'Value (Line (Cursor .. Comma_Index - 1))));
         Cursor := Comma_Index + 1;
      end loop;
   end Parse_Line;

   function Read_Input (File_Name : String) return Connection_Vectors.Vector is
      F : File_Type;
      Connections : Connection_Vectors.Vector;
   begin
      Open (F, In_File, File_Name);
      while not End_Of_File (F) loop
         Parse_Line (Connections, Get_Line (F));
      end loop;
      Close (F);
      return Connections;
   end Read_Input;

   function Get_Max_ID (Connections : Connection_Vectors.Vector)
      return Light_ID
   is
      Max_ID : Light_ID := Light_ID'First;
   begin
      for C of Connections loop
         Max_ID := Light_ID'Max (Max_ID, C.From);
         Max_ID := Light_ID'Max (Max_ID, C.To);
      end loop;
      return Max_ID;
   end Get_Max_ID;

   function Hash (ID : Light_ID) return Ada.Containers.Hash_Type is
      (Ada.Containers.Hash_Type (ID));

   package ID_Sets is new Ada.Containers.Hashed_Sets
      (Element_Type => Light_ID,
       Hash => Hash,
       Equivalent_Elements => "=");

   function Collect_Light_IDs (Connections : Connection_Vectors.Vector)
      return ID_Sets.Set
   is
      Result : ID_Sets.Set;
      Cursor : ID_Sets.Cursor;
      Inserted : Boolean;
   begin
      for C of Connections loop
         Result.Insert (C.From, Cursor, Inserted);
         Result.Insert (C.To, Cursor, Inserted);
      end loop;
      return Result;
   end Collect_Light_IDs;

   function Sqrt (N : Natural) return Natural is
      F : constant Float := Float (N);
      Sqrt_F : constant Float :=
         Ada.Numerics.Elementary_Functions.Sqrt (F);
      Sqrt_N : constant Natural := Natural (Sqrt_F);
   begin
      if Sqrt_N ** 2 /= N then
         raise Constraint_Error with "Not a perfect square:" & N'Image;
      end if;
      return Sqrt_N;
   end Sqrt;

   Connections : constant Connection_Vectors.Vector :=
      Read_Input ("input/day6.txt");
   Max_ID : constant Light_ID := Get_Max_ID (Connections);
   All_IDs : constant ID_Sets.Set := Collect_Light_IDs (Connections);
   Grid_Size : constant Natural := Sqrt (Natural (All_IDs.Length));

   --  Assume IDs are fairly dense and use them as indices directly
   type Connection_Matrix_Type is
      array (Light_ID'First .. Max_ID, Light_ID'First .. Max_ID) of Boolean
      with Pack;

   function Build_Connection_Matrix return Connection_Matrix_Type is
      M : Connection_Matrix_Type := [others => [others => False]];
   begin
      for C of Connections loop
         M (C.From, C.To) := True;
         M (C.To, C.From) := True;
      end loop;
      return M;
   end Build_Connection_Matrix;

   Connection_Matrix : constant Connection_Matrix_Type :=
      Build_Connection_Matrix;

   type Light_Grid_Type is
      array (1 .. Grid_Size, 1 .. Grid_Size) of Light_ID;

   function Build_Light_Grid return Light_Grid_Type is
      Corner_IDs : ID_Sets.Set;
      Edge_IDs : ID_Sets.Set;
      Middle_IDs : ID_Sets.Set;

      function Take_Corner return Light_ID is
         C : ID_Sets.Cursor := Corner_IDs.First;
         ID : constant Light_ID := Corner_IDs.Element (C);
      begin
         Corner_IDs.Delete (C);
         return ID;
      end Take_Corner;

      function Take_Corner (ID1 : Light_ID) return Light_ID is
         Found : ID_Sets.Cursor;
         V : Light_ID;
         use ID_Sets;
      begin
         for C in Corner_IDs.Iterate loop
            V := Corner_IDs.Element (C);
            if Connection_Matrix (V, ID1) then
               Found := C;
               exit;
            end if;
         end loop;
         if Found = ID_Sets.No_Element then
            raise Program_Error with "Corner not found";
         end if;
         Corner_IDs.Delete (Found);
         return V;
      end Take_Corner;

      function Take_Edge (ID1 : Light_ID) return Light_ID is
         use ID_Sets;
         Found : Cursor;
         V : Light_ID;
      begin
         for C in Edge_IDs.Iterate loop
            V := Edge_IDs.Element (C);
            if Connection_Matrix (V, ID1) then
               Found := C;
               exit;
            end if;
         end loop;
         if Found = No_Element then
            raise Program_Error with "Edge not found";
         end if;
         Edge_IDs.Delete (Found);
         return V;
      end Take_Edge;

      function Take_Edge (ID1, ID2 : Light_ID) return Light_ID is
         use ID_Sets;
         Found : Cursor;
         V : Light_ID;
      begin
         for C in Edge_IDs.Iterate loop
            V := Edge_IDs.Element (C);
            if Connection_Matrix (V, ID1) and then
               Connection_Matrix (V, ID2)
            then
               Found := C;
               exit;
            end if;
         end loop;
         if Found = No_Element then
            raise Program_Error with "Edge not found";
         end if;
         Edge_IDs.Delete (Found);
         return V;
      end Take_Edge;

      function Take_Middle (ID1, ID2 : Light_ID) return Light_ID is
         Found : ID_Sets.Cursor;
         V : Light_ID;
         use ID_Sets;
      begin
         for C in Middle_IDs.Iterate loop
            V := Middle_IDs.Element (C);
            if Connection_Matrix (V, ID1) and then
               Connection_Matrix (V, ID2)
            then
               Found := C;
               exit;
            end if;
         end loop;
         if Found = ID_Sets.No_Element then
            raise Program_Error with "Middle not found";
         end if;
         Middle_IDs.Delete (Found);
         return V;
      end Take_Middle;

      Light_Grid : Light_Grid_Type := [others => [others => Light_ID'Last]];
   begin
      for ID in Connection_Matrix'Range (1) loop
         declare
            Conn_Count : Natural := 0;
         begin
            for Other in Connection_Matrix'Range (2) loop
               if Connection_Matrix (ID, Other) then
                  Conn_Count := Conn_Count + 1;
               end if;
            end loop;
            case Conn_Count is
               when 0 => null;
               when 2 => Corner_IDs.Insert (ID);
               when 3 => Edge_IDs.Insert (ID);
               when 4 => Middle_IDs.Insert (ID);
               when others => raise Constraint_Error with
                  "Unexpected connection count from" & ID'Image &
                  ":" & Conn_Count'Image;
            end case;
         end;
      end loop;

      pragma Assert (Natural (Corner_IDs.Length) = 4);
      pragma Assert (Natural (Edge_IDs.Length) = (Grid_Size - 2) * 4);
      pragma Assert (Natural (Middle_IDs.Length) = (Grid_Size - 2) ** 2);

      Light_Grid (1, 1) := Take_Corner;
      for Col in 2 .. Grid_Size - 1 loop
         Light_Grid (1, Col) := Take_Edge (Light_Grid (1, Col - 1));
      end loop;
      Light_Grid (1, Grid_Size) := Take_Corner
         (Light_Grid (1, Grid_Size - 1));

      for Row in 2 .. Grid_Size - 1 loop
         Light_Grid (Row, 1) := Take_Edge (Light_Grid (Row - 1, 1));
         for Col in 2 .. Grid_Size - 1 loop
            Light_Grid (Row, Col) := Take_Middle
               (Light_Grid (Row, Col - 1), Light_Grid (Row - 1, Col));
         end loop;
         Light_Grid (Row, Grid_Size) := Take_Edge
            (Light_Grid (Row, Grid_Size - 1),
               Light_Grid (Row - 1, Grid_Size));
      end loop;

      Light_Grid (Grid_Size, 1) := Take_Corner
         (Light_Grid (Grid_Size - 1, 1));
      for Col in 2 .. Grid_Size - 1 loop
         Light_Grid (Grid_Size, Col) := Take_Edge
            (Light_Grid (Grid_Size, Col - 1));
      end loop;
      Light_Grid (Grid_Size, Grid_Size) := Take_Corner;

      pragma Assert (Corner_IDs.Is_Empty);
      pragma Assert (Edge_IDs.Is_Empty);
      pragma Assert (Middle_IDs.Is_Empty);

      return Light_Grid;
   end Build_Light_Grid;

   Light_Grid : constant Light_Grid_Type := Build_Light_Grid;

   function Part_1 return Light_ID is
      (Light_Grid (Grid_Size / 2 + 1, Grid_Size / 2 + 1));

   function Part_2 return String is
      type Local_Coord is record
         Row, Col : Positive;
      end record;

      type Global_Coord is record
         Row, Col : Integer;
      end record;

      type Orientation is record
         Transpose, Flip_Row, Flip_Col : Boolean;
      end record
      with Pack;

      type Shift is record
         Row, Col : Integer;
      end record;

      type Transform is record
         Orient : Orientation;
         Move : Shift;
      end record;

      All_Orientations : constant array (1 .. 8) of Orientation :=
         [(False, False, False),
          (False, False, True),
          (False, True,  False),
          (False, True,  True),
          (True,  False, False),
          (True,  False, True),
          (True,  True,  False),
          (True,  True,  True)];

      function Orient (C : Local_Coord; T : Orientation) return Local_Coord is
         Result : Local_Coord := (C.Row, C.Col);
         Tmp : Positive;
      begin
         if T.Transpose then
            Tmp := Result.Row;
            Result.Row := Result.Col;
            Result.Col := Tmp;
         end if;
         if T.Flip_Row then
            Result.Row := Grid_Size + 1 - Result.Row;
         end if;
         if T.Flip_Col then
            Result.Col := Grid_Size + 1 - Result.Col;
         end if;
         return Result;
      end Orient;

      function Move (C : Local_Coord; D : Shift) return Global_Coord is
         ((Row => C.Row + D.Row, Col => C.Col + D.Col));

      function Apply (C : Local_Coord; T : Transform)
         return Global_Coord
         is (Move (Orient (C, T.Orient), T.Move));

      function Coordinates_Of (ID : Light_ID) return Local_Coord is
      begin
         for Row in 1 .. Grid_Size loop
            for Col in 1 .. Grid_Size loop
               if Light_Grid (Row, Col) = ID then
                  return (Row, Col);
               end if;
            end loop;
         end loop;
         raise Program_Error with "ID not found in grid: " & ID'Image;
      end Coordinates_Of;

      Rel_Coord_Of_1    : constant Local_Coord := Coordinates_Of (1);
      Rel_Coord_Of_2    : constant Local_Coord := Coordinates_Of (2);
      Rel_Coord_Of_3    : constant Local_Coord := Coordinates_Of (3);
      Rel_Coord_Of_2026 : constant Local_Coord := Coordinates_Of (2026);

      Target_Coord_Of_1 : constant Global_Coord := (47, 30);
      Target_Coord_Of_2 : constant Global_Coord := (29, 59);
      Target_Coord_Of_3 : constant Global_Coord := (56, 35);

      function Find_Transform return Transform is
      begin
         for O of All_Orientations loop
            declare
               C1 : constant Local_Coord := Orient (Rel_Coord_Of_1, O);
               D : constant Shift :=
                  (Target_Coord_Of_1.Row - C1.Row,
                   Target_Coord_Of_1.Col - C1.Col);
               T : constant Transform := (O, D);
            begin
               if Target_Coord_Of_2 = Apply (Rel_Coord_Of_2, T) and then
                  Target_Coord_Of_3 = Apply (Rel_Coord_Of_3, T)
               then
                  return T;
               end if;
            end;
         end loop;
         raise Program_Error with "Transform not found";
      end Find_Transform;

      T : constant Transform := Find_Transform;
      Global_Coord_Of_2026 : constant Global_Coord :=
         Apply (Rel_Coord_Of_2026, T);
   begin
      return
         Ada.Strings.Fixed.Trim
            (Global_Coord_Of_2026.Row'Image, Ada.Strings.Left)
         & "," &
         Ada.Strings.Fixed.Trim
            (Global_Coord_Of_2026.Col'Image, Ada.Strings.Left);
   end Part_2;
begin
   Put_Line ("Part 1:" & Part_1'Image);
   Put_Line ("Part 2: " & Part_2);
end Day6;
