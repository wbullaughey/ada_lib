with Ada_Lib.Web.Page;
with AUnit.Assertions; use AUnit.Assertions;
with AUnit.Simple_Test_Cases;

package body Ada_Lib.Web.Tests is

   ---------------------------------------------------------------
   procedure Login_Form (
      Test                       : in out AUnit.Test_Cases.Test_Case'class) is
   pragma Unreferenced (Test);
   ---------------------------------------------------------------

      HTML                       : constant String :=
         "<!-- <form action=no><input type=password name=no></form> -->" &
         "<script>'<input type=password name=no>'</script>" &
         "<form action='/search'><input name=q></form>" &
         "<FORM action=""in?a=1&amp;b=2"">" &
         "<input type=hidden name=token value='x&quot;y'/>" &
         "<input type=email name=mail placeholder='a > b'>" &
         "<input type=password name=pass></FORM>";
      Form                       : constant Page.Form_Type :=
                                    Page.Find_Login_Form (HTML);
   begin
      Assert (Form.Found, "login form not found");
      Assert (Form.Action = "in?a=1&b=2", "action");
      Assert (Form.User_Field = "mail", "user field");
      Assert (Form.Password_Field = "pass", "password field");
      Assert (Form.Hidden.Last_Index = 1 and then
         Form.Hidden (1) = Field ("token", "x""y"), "hidden field");
      Assert (not Page.Find_Login_Form (
         "<form><input name=q></form>").Found, "form without a password");
      Assert (not Page.Find_Login_Form ("").Found, "empty page");
   end Login_Form;

   ---------------------------------------------------------------
   overriding
   function Name (
      Test                       : in     Test_Type) return AUnit.Message_String is
   pragma Unreferenced (Test);
   ---------------------------------------------------------------

   begin
      return AUnit.Format (Suite_Name);
   end Name;

   ---------------------------------------------------------------
   overriding
   procedure Register_Tests (
      Test                       : in out Test_Type) is
   ---------------------------------------------------------------

   begin
      Test.Add_Routine (AUnit.Test_Cases.Routine_Spec'(
         Routine        => Login_Form'access,
         Routine_Name   => AUnit.Format ("Login_Form")));

      Test.Add_Routine (AUnit.Test_Cases.Routine_Spec'(
         Routine        => Unsafe_Sites'access,
         Routine_Name   => AUnit.Format ("Unsafe_Sites")));

      Test.Add_Routine (AUnit.Test_Cases.Routine_Spec'(
         Routine        => URLs'access,
         Routine_Name   => AUnit.Format ("URLs")));
   end Register_Tests;

   ---------------------------------------------------------------
   function Suite return AUnit.Test_Suites.Access_Test_Suite is
   ---------------------------------------------------------------

      Test_Suite                 : constant AUnit.Test_Suites.Access_Test_Suite :=
                                    new AUnit.Test_Suites.Test_Suite;
      Tests                      : constant Ada_Lib.Unit_Test.Test_Cases.
                                    Test_Case_Class_Access := new Test_Type;

   begin
      Ada_Lib.Unit_Test.Suite (Suite_Name);  -- used for listing suites
      Test_Suite.Add_Test (AUnit.Simple_Test_Cases.Test_Case_Access (Tests));
      return Test_Suite;
   end Suite;

   ---------------------------------------------------------------
   -- passwords must not be sent to these
   procedure Unsafe_Sites (
      Test                       : in out AUnit.Test_Cases.Test_Case'class) is
   pragma Unreferenced (Test);
   ---------------------------------------------------------------

      Session                    : Session_Type;

   begin
      Assert (Page.Is_Safe ("HTTPS://example.com/x"), "https");
      Assert (Page.Is_Safe ("http://localhost:80/x"), "this computer");
      Assert (not Page.Is_Safe ("http://localhost.example.com"), "host");
      Assert (not Page.Is_Safe ("http://localhost:1@example.com"), "user");

      begin
         Session.Set_Basic_Login ("http://example.com", "user", "password");
         Assert (False, "a login for http was accepted");
      exception
         when Login_Error =>
            Null;
      end;

      begin
         Assert (False, "JSON was sent with http: " &
            Session.Post_JSON ("http://example.com", "{}"));
      exception
         when Web_Error =>
            Null;
      end;
   end Unsafe_Sites;

   ---------------------------------------------------------------
   procedure URLs (
      Test                       : in out AUnit.Test_Cases.Test_Case'class) is
   pragma Unreferenced (Test);
   ---------------------------------------------------------------

      Base                       : constant String :=
                                    "https://example.com/a/b?c=/d";

      ------------------------------------------------------------
      procedure Check (
         Reference               : in     String;
         Expected                : in     String) is
      ------------------------------------------------------------

         Result                  : constant String :=
                                    Page.Absolute_URL (Base, Reference);
      begin
         Assert (Result = Expected, """" & Reference & """ gave " & Result);
      end Check;
      ------------------------------------------------------------

   begin
      Check ("", Base);
      Check ("x", "https://example.com/a/x");
      Check ("/x", "https://example.com/x");
      Check ("?x", "https://example.com/a/b?x");
      Check ("//other.com/x", "https://other.com/x");
      Check ("http://other.com/x", "http://other.com/x");
      Assert (Page.Absolute_URL ("https://example.com", "x") =
         "https://example.com/x", "site without a path");
      Assert (Page.Site ("HTTPS://Example.com:8080/X") =
         "https://example.com:8080", "site");
   end URLs;

end Ada_Lib.Web.Tests;
