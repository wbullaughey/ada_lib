--  Read pages and files from web sites that need a login.
--
--     Session  : Ada_Lib.Web.Session_Type;
--     ...
--     Session.Login ("https://example.com/login", User, Password);
--     Put_Line (Session.Get ("https://example.com/reports"));
--     Session.Download ("https://example.com/report.pdf", "report.pdf");
--
--  Login fills in the login form of a page, the way a browser does, and the
--  session keeps the cookies the site sends back. For a site where the
--  browser itself asks for the name and password use Set_Basic_Login.
--  Cookies are kept in a directory only this user can read, which is deleted
--  when the session goes out of scope.
--
--  It can't log in to sites which
--     build the login form with JavaScript,
--     ask for the user name and the password on separate pages, or
--     want a code from a phone or a CAPTCHA.
--
--  Passwords are only sent to https URLs, or to this computer. Don't put them
--  in source files or on command lines, read them from the environment or the
--  Keychain.
--
--  Needs curl on PATH. Use a session from one task at a time. A request that
--  takes longer than two minutes fails.

with Ada.Strings.Unbounded;
private with Ada.Finalization;

package Ada_Lib.Web is

   -- the site can't be reached or refused the request
   Web_Error                     : exception;

   -- the login failed or has expired
   Login_Error                   : exception;

   -- a field of a form
   type Field_Type               is record
      Name                       : Ada.Strings.Unbounded.Unbounded_String;
      Value                      : Ada.Strings.Unbounded.Unbounded_String;
   end record;

   type Field_Array              is array (Positive range <>) of Field_Type;

   No_Fields                     : constant Field_Array (1 .. 0) :=
                                    (others => <>);

   type Session_Type             is tagged limited private;

   function Field (
      Name                       : in     String;
      Value                      : in     String
   ) return Field_Type;

   -- Page_URL is the page with the login form. Its hidden fields are sent too.
   -- User_Field and Password_Field are the names of the form's fields. If they
   -- are empty the form's password field is used, and the text or email field
   -- before it.
   -- Other_Fields are sent as well, for sites that need more.
   -- Logged_In_Text is text that is only on the page shown after logging in,
   -- "Log out" for instance. If it is empty the login is taken to have worked
   -- if that page doesn't have a login form.
   -- Cookies from an earlier login are deleted first.
   -- raises Login_Error if the login fails, Web_Error for other problems
   procedure Login (
      Session                    : in out Session_Type;
      Page_URL                   : in     String;
      User                       : in     String;
      Password                   : in     String;
      User_Field                 : in     String := "";
      Password_Field             : in     String := "";
      Other_Fields               : in     Field_Array := No_Fields;
      Logged_In_Text             : in     String := "");

   -- sends User and Password with each request to the site of Site_URL, and to
   -- no other site. Nothing is sent until the first request, so it raises
   -- Login_Error if they are wrong
   procedure Set_Basic_Login (
      Session                    : in out Session_Type;
      Site_URL                   : in     String;
      User                       : in     String;
      Password                   : in     String);

   -- forgets cookies and passwords. The site isn't told
   procedure Close (
      Session                    : in out Session_Type);

   -- returns the page. Redirects are followed.
   -- raises Login_Error if the site answers with the login page or status 401,
   -- Web_Error if it can't be read
   function Get (
      Session                    : in out Session_Type;
      URL                        : in     String
   ) return String;

   -- sends a form and returns the page the site answers with. see Get
   function Post (
      Session                    : in out Session_Type;
      URL                        : in     String;
      Fields                     : in     Field_Array
   ) return String;

   -- sends a JSON document and returns what the site answers with. see Get.
   -- raises Web_Error, without sending it, if URL isn't https or this computer
   function Post_JSON (
      Session                    : in out Session_Type;
      URL                        : in     String;
      Document                   : in     String
   ) return String;

   -- stores what URL returns in the file Path. A file that is already there is
   -- replaced, but only if the download works. see Get
   procedure Download (
      Session                    : in out Session_Type;
      URL                        : in     String;
      Path                       : in     String);

   Debug                         : Boolean := False;

private

   use Ada.Strings.Unbounded;

   type Session_Type             is new Ada.Finalization.Limited_Controlled
                                    with record
      Basic_Password             : Unbounded_String;
      Basic_Site                 : Unbounded_String;  -- "" if not used
      Basic_User                 : Unbounded_String;
      Directory                  : Unbounded_String;  -- "" until needed
      Login_Page                 : Unbounded_String;  -- "" if not logged in
   end record;

   overriding
   procedure Finalize (
      Session                    : in out Session_Type);

end Ada_Lib.Web;
