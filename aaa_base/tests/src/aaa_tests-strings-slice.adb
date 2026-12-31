pragma Alire_Test (Should_Fail, False);

with AAA.Strings; use AAA.Strings;

procedure Aaa_Tests.Strings.Slice is

   -----------
   -- Check --
   -----------

   procedure Check (V : AAA.Strings.Vector; Expected : String) is
      Result : constant String := V.Flatten (",");
   begin
      Assert (Result = Expected,
              "expected """ & Expected & """ but got """ & Result & """");
   end Check;

   ABC : constant AAA.Strings.Vector := Empty_Vector & "A" & "B" & "C";

   ------------------
   -- Check_Raises --
   ------------------

   procedure Check_Raises (First, Last : Integer) is
   begin
      declare
         Unused : constant AAA.Strings.Vector := ABC.Slice (First, Last);
      begin
         null;
      end;
      Assert (False,
              "slice" & First'Image & " .." & Last'Image & " didn't raise");
   exception
      when Constraint_Error =>
         null;
   end Check_Raises;

begin

   --  Regular slices

   Check (ABC.Slice (1, 3), "A,B,C");
   Check (ABC.Slice (2, 3), "B,C");
   Check (ABC.Slice (2, 2), "B");

   --  Empty slices

   Check (ABC.Slice (1, 0), "");
   Check (ABC.Slice (3, 1), "");
   Check (Empty_Vector.Slice (1, 0), "");

   --  Out of bounds

   Check_Raises (0, 2);
   Check_Raises (2, 4);

   --  Up_To, which accepts any lower position

   Check (ABC.Up_To (3), "A,B,C");
   Check (ABC.Up_To (1), "A");
   Check (ABC.Up_To (0), "");
   Check (ABC.Up_To (-1), "");
   Check (Empty_Vector.Up_To (0), "");

   --  From

   Check (ABC.From (1), "A,B,C");
   Check (ABC.From (3), "C");
   Check (ABC.From (4), "");
   Check (Empty_Vector.From (1), "");

end Aaa_Tests.Strings.Slice;
