with Ada_Lib.Unit_Test.Test_Cases;
with AUnit.Test_Cases;
with AUnit.Test_Suites;

-- tests that don't need a network connection
package Ada_Lib.Web.Tests is

   Suite_Name                    : constant String := "Web";

   type Test_Type                is new Ada_Lib.Unit_Test.Test_Cases.
                                    Test_Case_Type with null record;

   procedure Login_Form (
      Test                       : in out AUnit.Test_Cases.Test_Case'class);

   overriding
   function Name (
      Test                       : in     Test_Type) return AUnit.Message_String;

   overriding
   procedure Register_Tests (
      Test                       : in out Test_Type);

   function Suite return AUnit.Test_Suites.Access_Test_Suite;

   procedure Unsafe_Sites (
      Test                       : in out AUnit.Test_Cases.Test_Case'class);

   procedure URLs (
      Test                       : in out AUnit.Test_Cases.Test_Case'class);

end Ada_Lib.Web.Tests;
