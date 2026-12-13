with Ada_Lib.Unit_Test.Test_Cases;
with AUnit.Test_Cases;
with AUnit.Test_Suites;

-- tests that don't need a network connection or a Google account
package Ada_Lib.Sheet.Tests is

   Suite_Name                    : constant String := "Sheet";

   type Test_Type                is new Ada_Lib.Unit_Test.Test_Cases.
                                    Test_Case_Type with null record;

   procedure Column_Conversion (
      Test                       : in out AUnit.Test_Cases.Test_Case'class);

   procedure JSON_Text (
      Test                       : in out AUnit.Test_Cases.Test_Case'class);

   overriding
   function Name (
      Test                       : in     Test_Type) return AUnit.Message_String;

   procedure Open_Failures (
      Test                       : in out AUnit.Test_Cases.Test_Case'class);

   overriding
   procedure Register_Tests (
      Test                       : in out Test_Type);

   procedure Slice_Values (
      Test                       : in out AUnit.Test_Cases.Test_Case'class);

   function Suite return AUnit.Test_Suites.Access_Test_Suite;

end Ada_Lib.Sheet.Tests;
