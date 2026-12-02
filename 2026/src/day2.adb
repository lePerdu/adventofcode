with Ada.Containers.Vectors;
with Ada.Text_IO; use Ada.Text_IO;

procedure Day2 is
   type Waypoint is
      (Red, Orange, Yellow, Green, Blue, Violet);

   --  TODO: Is there a more direct way to do this mapping?
   function From_Char (C : Character) return Waypoint is
   begin
      case C is
         when 'r' => return Red;
         when 'o' => return Orange;
         when 'y' => return Yellow;
         when 'g' => return Green;
         when 'b' => return Blue;
         when 'v' => return Violet;
         when others =>
            raise Data_Error with "Invalid waypoint character: " & C;
      end case;
   end From_Char;

   package Waypoint_Vectors is new Ada.Containers.Vectors
      (Index_Type => Positive, Element_Type => Waypoint);
   use Waypoint_Vectors;

   Program : Vector;

   procedure Append_Waypoints (Input : String) is
   begin
      for C of Input loop
         Program.Append (From_Char (C));
      end loop;
   end Append_Waypoints;

   procedure Read_Input (File_Path : String) is
      F : File_Type;
   begin
      Open (F, In_File, File_Path);
      while not End_Of_File (F) loop
         Append_Waypoints (Get_Line (F));
      end loop;
      Close (F);
   end Read_Input;

   type Robot_Position is new Natural;
   --  TODO: Is there an attribute for number of enum elements?
   type Color_Position is mod 6;

   function Distance_To_Next (From : Robot_Position; To : Waypoint)
   return Robot_Position is
      From_Mod : constant Color_Position :=
         Color_Position'Mod (From);
      To_Mod : constant Color_Position :=
         Color_Position'Mod (Waypoint'Pos (To));
      Rel : constant Color_Position := To_Mod - From_Mod;
   begin
      if Rel = 0 then
         return 6;
      else
         return Robot_Position (Rel);
      end if;
   end Distance_To_Next;

   function Part_1 return Robot_Position is
      Pos : Robot_Position := 0;
   begin
      for WP of Program loop
         Pos := Pos + Distance_To_Next (Pos, WP);
      end loop;
      return Pos;
   end Part_1;

   function Part_2 return Robot_Position is
      type Waypoint_Counts is array (Waypoint) of Natural;
      Counts : Waypoint_Counts := [others => 0];

      Steps : Natural := 0;
      Best : Waypoint;
      Best_Dist : Robot_Position;
      Pos : Robot_Position := 0;
      Dist : Robot_Position;
   begin
      for WP of Program loop
         Counts (WP) := Counts (WP) + 1;
      end loop;

      while Steps < Natural (Program.Length) loop
         Best_Dist := 0;
         for WP in Waypoint loop
            if Counts (WP) >= 1 then
               Dist := Distance_To_Next (Pos, WP);
               if Dist > Best_Dist then
                  Best := WP;
                  Best_Dist := Dist;
               end if;
            end if;
         end loop;
         pragma Assert (Best_Dist > 0);
         pragma Assert (Counts (Best) > 0);

         Pos := Pos + Best_Dist + 6 * (Robot_Position (Counts (Best)) - 1);
         Steps := Steps + Counts (Best);
         Counts (Best) := 0;
      end loop;

      for N of Counts loop
         pragma Assert (N = 0);
      end loop;

      return Pos;
   end Part_2;
begin
   Read_Input ("input/day2.txt");

   Put_Line ("Part 1:" & Part_1'Image);
   Put_Line ("Part 2:" & Part_2'Image);
end Day2;
