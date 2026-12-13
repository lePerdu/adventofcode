with Ada.Containers.Hashed_Sets;
with Ada.Text_IO; use Ada.Text_IO;
with Grids;

procedure Day9 is
   type Tile is
      (Obstruction, Damaged, Up_Down, Left_Right,
       Down_Right, Down_Left, Up_Right, Up_Left);
   subtype Connection_Tile is Tile range Up_Down .. Up_Left;

   Parse_Error : exception;

   function From_Character (C : Character) return Tile is
      (case C is
         when '#' => Obstruction,
         when '.' => Damaged,
         when '|' => Up_Down,
         when '-' => Left_Right,
         when 'F' => Down_Right,
         when '7' => Down_Left,
         when 'L' => Up_Right,
         when 'J' => Up_Left,
         when others => raise Parse_Error);

   package Tile_Grids is new Grids
      (Index_Type => Positive, Element_Type => Tile);
   subtype Board_Grid is Tile_Grids.Grid;

   type Direction is (Up, Down, Left, Right);

   type Direction_Set is array (Direction) of Boolean;
   No_Directions : constant Direction_Set := [others => False];
   All_Directions : constant Direction_Set := [others => True];

   function Contains (S : Direction_Set; D : Direction) return Boolean is
      (case D is
         when Up    => S (Up),
         when Down  => S (Down),
         when Left  => S (Left),
         when Right => S (Right));
   function Intersection (S1, S2 : Direction_Set) return Direction_Set is
      ([Up    => S1 (Up)    and then S2 (Up),
        Down  => S1 (Down)  and then S2 (Down),
        Left  => S1 (Left)  and then S2 (Left),
        Right => S1 (Right) and then S2 (Right)]);

   function Tile_Connections (T : Connection_Tile)
      return Direction_Set is (case T is
         when Up_Down     => [Up => True, Down => True, others => False],
         when Left_Right  => [Left => True, Right => True, others => False],
         when Down_Right  => [Down => True, Right => True, others => False],
         when Down_Left   => [Down => True, Left => True, others => False],
         when Up_Right    => [Up => True, Right => True, others => False],
         when Up_Left     => [Up => True, Left => True, others => False]);

   function Tile_Must_Connect (T : Tile)
      return Direction_Set is (case T is
         when Obstruction | Damaged => No_Directions,
         when others => Tile_Connections (T));

   function Tile_Can_Connect (T : Tile)
      return Direction_Set is (case T is
         when Obstruction => No_Directions,
         when Damaged => All_Directions,
         when others => Tile_Connections (T));

   function In_Bounds (B : Board_Grid; Row, Col : Natural) return Boolean
      is (Row in B'Range (1) and then Col in B'Range (2));

   function Position_Directions (B : Board_Grid; Row, Col : Positive)
      return Direction_Set
      with Pre => (In_Bounds (B, Row, Col))
   is
      Result : Direction_Set := All_Directions;
   begin
      if Row = B'First (1) then
         Result (Up) := False;
      end if;
      if Row = B'Last (1) then
         Result (Down) := False;
      end if;
      if Col = B'First (2) then
         Result (Left) := False;
      end if;
      if Col = B'Last (2) then
         Result (Right) := False;
      end if;
      return Result;
   end Position_Directions;

   function Cell_Can_Connect (B : Board_Grid; Row, Col : Natural)
      return Direction_Set
      is (if In_Bounds (B, Row, Col)
         then Intersection
            (Position_Directions (B, Row, Col),
             Tile_Can_Connect (B (Row, Col)))
         else No_Directions);

   function Cell_Must_Connect (B : Board_Grid; Row, Col : Natural)
      return Direction_Set
      is (if In_Bounds (B, Row, Col)
         --  Grid is malformed if Position_Directions doesn't contain
         --  Tile_Must_Connect
         then Tile_Must_Connect (B (Row, Col))
         else No_Directions);

   function Read_Input is new Tile_Grids.Read_From_File
      (From_Character => From_Character);

   Main_Board : constant Board_Grid := Read_Input ("input/day9.txt");

   --  function To_Character (T : Tile) return Character is
   --     (case T is
   --        when Obstruction => '#',
   --        when Damaged     => '.',
   --        when Up_Down     => '|',
   --        when Left_Right  => '-',
   --        when Down_Right  => 'F',
   --        when Down_Left   => '7',
   --        when Up_Right    => 'L',
   --        when Up_Left     => 'J');

   --  procedure Put_Board (B : Board_Grid) is
   --  begin
   --     New_Line;
   --     for Row in B'Range (1) loop
   --        for Col in B'Range (2) loop
   --           Put (To_Character (B (Row, Col)));
   --        end loop;
   --        New_Line;
   --     end loop;
   --  end Put_Board;

   type Cost_Type is new Long_Integer;

   function Must_Connect (Board : Board_Grid; Row, Col : Positive)
      return Direction_Set
   is
      Result : Direction_Set;
   begin
      Result (Up) :=
         Contains (Cell_Must_Connect (Board, Row - 1, Col), Down);
      Result (Down) :=
         Contains (Cell_Must_Connect (Board, Row + 1, Col), Up);
      Result (Left) :=
         Contains (Cell_Must_Connect (Board, Row, Col - 1), Right);
      Result (Right) :=
         Contains (Cell_Must_Connect (Board, Row, Col + 1), Left);
      return Result;
   end Must_Connect;

   function Can_Connect (Board : Board_Grid; Row, Col : Positive)
      return Direction_Set
   is
      Result : Direction_Set;
   begin
      Result (Up) :=
         Contains (Cell_Can_Connect (Board, Row - 1, Col), Down);
      Result (Down) :=
         Contains (Cell_Can_Connect (Board, Row + 1, Col), Up);
      Result (Left) :=
         Contains (Cell_Can_Connect (Board, Row, Col - 1), Right);
      Result (Right) :=
         Contains (Cell_Can_Connect (Board, Row, Col + 1), Left);
      Result := Intersection (Result, Position_Directions (Board, Row, Col));
      return Result;
   end Can_Connect;

   function Board_Cost (Board : Board_Grid) return Cost_Type is
      Base, Multiplier, Total : Cost_Type := 0;
   begin
      for Row in Board'Range (1) loop
         for Col in Board'Range (2) loop
            Base := (case Board (Row, Col) is
               when Up_Down    => 2,
               when Left_Right => 3,
               when Down_Right => 5,
               when Down_Left  => 7,
               when Up_Right   => 11,
               when Up_Left    => 13,
               when others     => 0);
            Multiplier := 1 +
               Cost_Type (Row - Board'First (1)) +
               1000 * Cost_Type (Col - Board'First (2));
            Total := Total + Base * Multiplier;
         end loop;
      end loop;
      return Total;
   end Board_Cost;

   function Part_1 return Cost_Type is
      Derived : Board_Grid := Main_Board;

      Can_Conn, Must_Conn : Direction_Set;
      Updated : Boolean;
   begin
      loop
         Updated := False;
         for Row in Derived'Range (1) loop
            for Col in Derived'Range (2) loop
               if Derived (Row, Col) = Damaged then
                  Must_Conn := Must_Connect (Derived, Row, Col);
                  Can_Conn := Can_Connect (Derived, Row, Col);
                  for T in Connection_Tile loop
                     declare
                        TC : constant Direction_Set := Tile_Connections (T);
                     begin
                        if Must_Conn = TC or else Can_Conn = TC then
                           Derived (Row, Col) := T;
                           Updated := True;
                           exit;
                        end if;
                     end;
                  end loop;
               end if;
            end loop;
         end loop;

         exit when not Updated;
      end loop;

      return Board_Cost (Derived);
   end Part_1;

   function Part_2 return Cost_Type is
      type Coord is record
         --  TODO: Use 16-bit indices to save space?
         Row, Col : Positive;
      end record;
      type Group_ID is new Coord;

      type Constraint is record
         Group : Group_ID;
         Cell : Tile;
         Can_Conn, Must_Conn : Direction_Set;
      end record;

      package Constraint_Grids is new Grids
         (Index_Type => Positive, Element_Type => Constraint);

      Constraints : Constraint_Grids.Grid
         (Main_Board'Range (1), Main_Board'Range (2));

      --  TODO: Better hash function?
      function Hash (C : Coord) return Ada.Containers.Hash_Type is
         use Ada.Containers;
      begin
         return (Hash_Type (C.Row) * 37) or Hash_Type (C.Col);
      end Hash;

      --  TODO: use Bounded since size is bounded by grid size?
      --  Need to check performance
      package Coord_Set is new Ada.Containers.Hashed_Sets
         (Element_Type => Coord, Hash => Hash, Equivalent_Elements => "=");
      Propagate_Queue : Coord_Set.Set;

      function Pop_Queue return Coord is
         Cursor : Coord_Set.Cursor := Propagate_Queue.First;
         Result : constant Coord := Propagate_Queue.Element (Cursor);
      begin
         Propagate_Queue.Delete (Cursor);
         return Result;
      end Pop_Queue;

      procedure Ensure_Connected
         (Row, Col : Natural; Group : Group_ID; Dir : Direction)
      is
         Changed : Boolean := False;
      begin
         if Row in Constraints'Range (1) and then
            Col in Constraints'Range (2)
         then
            if Constraints (Row, Col).Group /= Group then
               Constraints (Row, Col).Group := Group;
               Changed := True;
            end if;
            if not Constraints (Row, Col).Must_Conn (Dir) then
               Constraints (Row, Col).Must_Conn (Dir) := True;
               Changed := True;
            end if;
            --  TODO: Check + set tile type
            --  Error if current tile disagrees with new constraints?
            if Changed then
               Propagate_Queue.Include ((Row, Col));
            end if;
         end if;
      end Ensure_Connected;

      procedure Ensure_Not_Connected (Row, Col : Natural; Dir : Direction) is
         Changed : Boolean := False;
      begin
         if Row in Constraints'Range (1) and then
            Col in Constraints'Range (2)
         then
            if Constraints (Row, Col).Can_Conn (Dir) then
               Constraints (Row, Col).Can_Conn (Dir) := False;
               Changed := True;
            end if;
            --  TODO: Check + set tile type
            --  Error if current tile disagrees with new constraints?
            if Changed then
               Propagate_Queue.Include ((Row, Col));
            end if;
         end if;
      end Ensure_Not_Connected;

      function Group_Is (Group : Group_ID; Row, Col : Natural) return Boolean
         is (Row in Constraints'Range (1) and then
             Col in Constraints'Range (2) and then
             Constraints (Row, Col).Group = Group);
   begin
      for Row in Main_Board'Range (1) loop
         for Col in Main_Board'Range (2) loop
            Constraints (Row, Col).Cell := Main_Board (Row, Col);
            Constraints (Row, Col).Group := (Row, Col);
            if Main_Board (Row, Col) in Connection_Tile then
               Constraints (Row, Col).Must_Conn :=
                  Tile_Connections (Main_Board (Row, Col));
               Constraints (Row, Col).Can_Conn :=
                  Constraints (Row, Col).Must_Conn;
            else
               Constraints (Row, Col).Can_Conn := Intersection
                  (Tile_Can_Connect (Main_Board (Row, Col)),
                     Position_Directions (Main_Board, Row, Col));
               Constraints (Row, Col).Must_Conn :=
                  Tile_Must_Connect (Main_Board (Row, Col));
            end if;

            Propagate_Queue.Insert ((Row, Col));
         end loop;
      end loop;

      while not Propagate_Queue.Is_Empty loop
         declare
            This : constant Coord := Pop_Queue;
            Row : constant Positive := This.Row;
            Col : constant Positive := This.Col;
            This_Constraint : Constraint renames Constraints (Row, Col);
         begin
            --  Don't make a loop unless forced to (which should be the last?)
            if not This_Constraint.Must_Conn (Up) and then
               Group_Is (This_Constraint.Group, Row - 1, Col)
            then
               Ensure_Not_Connected (Row - 1, Col, Down);
               Ensure_Not_Connected (Row, Col, Up);
            end if;
            if not This_Constraint.Must_Conn (Down) and then
               Group_Is (This_Constraint.Group, Row + 1, Col)
            then
               Ensure_Not_Connected (Row + 1, Col, Up);
               Ensure_Not_Connected (Row, Col, Down);
            end if;
            if not This_Constraint.Must_Conn (Left) and then
               Group_Is (This_Constraint.Group, Row, Col - 1)
            then
               Ensure_Not_Connected (Row, Col - 1, Right);
               Ensure_Not_Connected (Row, Col, Left);
            end if;
            if not This_Constraint.Must_Conn (Right) and then
               Group_Is (This_Constraint.Group, Row, Col + 1)
            then
               Ensure_Not_Connected (Row, Col + 1, Left);
               Ensure_Not_Connected (Row, Col, Right);
            end if;

            if This_Constraint.Cell not in Connection_Tile then
               for T in Connection_Tile loop
                  declare
                     TC : constant Direction_Set := Tile_Connections (T);
                  begin
                     if This_Constraint.Must_Conn = TC or else
                        This_Constraint.Can_Conn = TC
                     then
                        This_Constraint.Cell := T;
                        This_Constraint.Must_Conn := TC;
                        This_Constraint.Can_Conn := TC;
                        Propagate_Queue.Include (This);
                        exit;
                     end if;
                  end;
               end loop;
            end if;

            if This_Constraint.Must_Conn (Up) then
               Ensure_Connected (Row - 1, Col, This_Constraint.Group, Down);
            end if;
            if This_Constraint.Must_Conn (Down) then
               Ensure_Connected (Row + 1, Col, This_Constraint.Group, Up);
            end if;
            if This_Constraint.Must_Conn (Left) then
               Ensure_Connected (Row, Col - 1, This_Constraint.Group, Right);
            end if;
            if This_Constraint.Must_Conn (Right) then
               Ensure_Connected (Row, Col + 1, This_Constraint.Group, Left);
            end if;

            --  TODO: Propagate "can't connect" as well?
            if not This_Constraint.Can_Conn (Up) then
               Ensure_Not_Connected (Row - 1, Col, Down);
            end if;
            if not This_Constraint.Can_Conn (Down) then
               Ensure_Not_Connected (Row + 1, Col, Up);
            end if;
            if not This_Constraint.Can_Conn (Left) then
               Ensure_Not_Connected (Row, Col - 1, Right);
            end if;
            if not This_Constraint.Can_Conn (Right) then
               Ensure_Not_Connected (Row, Col + 1, Left);
            end if;
         end;
      end loop;

      declare
         Derived : constant Board_Grid :=
            [for Row in Main_Board'Range (1) =>
               [for Col in Main_Board'Range (2) =>
                  Constraints (Row, Col).Cell]];
         Damaged_Count : Natural := 0;
      begin
         for Row in Derived'Range (1) loop
            for Col in Derived'Range (2) loop
               if Derived (Row, Col) = Damaged then
                  Damaged_Count := Damaged_Count + 1;
               end if;
            end loop;
         end loop;

         if Damaged_Count > 0 then
            Put_Line ("Part 2: unsolved: " &
                      Damaged_Count'Image &
                      " damaged pieces remaining");
            return 0;
         end if;
         return Board_Cost (Derived);
      end;
   end Part_2;
begin
   Put_Line ("Part 1:" & Part_1'Image);
   Put_Line ("Part 2:" & Part_2'Image);
end Day9;
