--  Finds the login form in a page, and works with URLs.

with Ada.Containers.Vectors;

private package Ada_Lib.Web.Page is

   package Field_Package         is new Ada.Containers.Vectors (
      Positive, Field_Type);

   type Form_Type                is record
      Found                      : Boolean := False;
      Action                     : Unbounded_String;  -- as in the page
      Hidden                     : Field_Package.Vector;
      Password_Field             : Unbounded_String;
      User_Field                 : Unbounded_String;
   end record;

   -- see Ada_Lib.Web.Login for User_Field and Password_Field
   function Find_Login_Form (
      HTML                       : in     String;
      User_Field                 : in     String := "";
      Password_Field             : in     String := ""
   ) return Form_Type;

   -- replaces character references, "&amp;" => "&"
   function Decode (
      Text                       : in     String
   ) return String;

   -- the URL of a link to Reference in the page Base
   function Absolute_URL (
      Base                       : in     String;
      Reference                  : in     String
   ) return String;

   -- lower case start of URL up to the path, "https://example.com:8080".
   -- raises Web_Error if it isn't an http or https URL
   function Site (
      URL                        : in     String
   ) return String;

   -- URL without a query or fragment
   function Without_Query (
      URL                        : in     String
   ) return String;

   -- https, or this computer
   function Is_Safe (
      URL                        : in     String
   ) return Boolean;

end Ada_Lib.Web.Page;
