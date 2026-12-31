pragma Alire_Test (Should_Fail, False);

with AAA.Strings; use AAA.Strings;

procedure Aaa_Tests.Strings.Concatenate is

   -----------
   -- Check --
   -----------

   procedure Check (V : AAA.Strings.Vector; Expected : String) is
      Result : constant String := V.Flatten (",");
   begin
      Assert (Result = Expected,
              "expected """ & Expected & """ but got """ & Result & """");
   end Check;

   AB : constant AAA.Strings.Vector := Empty_Vector & "A" & "B";
   CD : constant AAA.Strings.Vector := Empty_Vector & "C" & "D";

begin

   --  Vector & String

   Check (AB, "A,B");
   Check (AB.Append ("C"), "A,B,C");

   --  Vector & Vector

   Check (AB & CD, "A,B,C,D");
   Check (AB.Append (CD), "A,B,C,D");
   Check (AB & Empty_Vector, "A,B");
   Check (Empty_Vector & AB, "A,B");

   --  String & Vector

   Check ("X" & AB, "X,A,B");
   Check ("X" & Empty_Vector, "X");
   Assert (AAA.Strings.Vector'("X" & AB).First_Index = 1,
           "First_Index /= 1");

   --  Operands are not modified

   Check (AB, "A,B");
   Check (CD, "C,D");

end Aaa_Tests.Strings.Concatenate;
