with Ada.Directories;
with Ada.Exceptions;
with Ada.Strings.Fixed;
with Ada_Lib.Directory;       use Ada_Lib.Directory;
with Ada_Lib.Tools;           use Ada_Lib.Tools;
with Ada_Lib.Trace;           use Ada_Lib.Trace;
with Ada_Lib.Web.Page;        use Ada_Lib.Web.Page;

package body Ada_Lib.Web is

   LF                            : constant Character := ASCII.LF;

   -- the name requests give, a browser's: some sites, such as IconCMO's,
   -- answer curl's own with HTTP 403
   User_Agent                    : constant String :=
                                    "Mozilla/5.0 (Macintosh; Intel Mac OS X " &
                                    "10_15_7) AppleWebKit/537.36 (KHTML, " &
                                    "like Gecko) Chrome/131.0 Safari/537.36";

   -------------------------------------------------------------------
   -- makes a request, Options are added to curl's configuration.
   -- raises an exception unless the site answers with success
   function Request (
      Session                    : in out Session_Type'class;
      URL                        : in     String;
      Options                    : in     String := ""
   ) return Http_Response is
   -------------------------------------------------------------------

      Address                    : constant String := URL;
      Root                       : constant String := Site (Address);

   begin
      Log_Here (Debug, "request " & Without_Query (Address));
      if Length (Session.Directory) = 0 then
         Session.Directory := To_Unbounded_String (Make_Private_Directory);
      end if;

      declare
         Jar                     : constant String := Config_Quote (
                                    To_String (Session.Directory) &
                                    "/cookies");
         Reply                   : constant Http_Response := Curl_Http (
                                    "url = " & Config_Quote (Address) & LF &
                                    "location" & LF &
                                    "max-redirs = 20" & LF &
                                    "compressed" & LF &
                                    -- some sites refuse curl's own name
                                    "user-agent = " & Config_Quote (
                                       User_Agent) & LF &
                                    "cookie = " & Jar & LF &
                                    "cookie-jar = " & Jar & LF &
                                    -- don't go from https to http
                                    "proto = ""=http,https""" & LF &
                                    "proto-redir = " &
                                    (if Root (Root'first + 4) = 's' then
                                       """=https"""
                                    else
                                       """=http,https""") & LF &
                                    -- curl doesn't send it to other sites
                                    -- it is redirected to
                                    (if Session.Basic_Site = Root then
                                       "user = " & Config_Quote (
                                          To_String (Session.Basic_User) &
                                          ":" &
                                          To_String (Session.Basic_Password)) &
                                       LF
                                    else
                                       "") &
                                    Options);
      begin
         Log_Here (Debug, "status" & Reply.Status'img & " from " &
            Without_Query (To_String (Reply.URL)));

         if Reply.Status = 401 then
            raise Login_Error with
               "the site wants a login for " & Without_Query (Address);
         elsif Reply.Status not in 200 .. 299 then
            raise Web_Error with "request for " & Without_Query (Address) &
               " failed (HTTP" & Reply.Status'img & ")";
         elsif Length (Session.Login_Page) > 0 and then
               Without_Query (To_String (Reply.URL)) =
                  Session.Login_Page and then
               Without_Query (Address) /= Session.Login_Page then
            raise Login_Error with "the login has expired, " &
               Without_Query (Address) & " went to the login page";
         end if;
         return Reply;
      end;

   exception
      when Fault: Tool_Error | IO_Failed =>
         raise Web_Error with Ada.Exceptions.Exception_Message (Fault);
   end Request;

   -------------------------------------------------------------------
   function Form_Data (
      Fields                     : in     Field_Array
   ) return String is
   -------------------------------------------------------------------

      Data                       : Unbounded_String;

   begin
      for Item of Fields loop
         Append (Data, (if Length (Data) = 0 then "" else "&") &
            Percent_Encode (To_String (Item.Name)) & "=" &
            Percent_Encode (To_String (Item.Value)));
      end loop;
      return "data-raw = " & Config_Quote (To_String (Data)) & LF;
   end Form_Data;

   -------------------------------------------------------------------
   procedure Close (
      Session                    : in out Session_Type) is
   -------------------------------------------------------------------

   begin
      if Length (Session.Directory) > 0 then
         Delete (To_String (Session.Directory), Allow_Directories,
            Ignore_Errors => True);
      end if;
      Session.Basic_Password := Null_Unbounded_String;
      Session.Basic_Site := Null_Unbounded_String;
      Session.Basic_User := Null_Unbounded_String;
      Session.Directory := Null_Unbounded_String;
      Session.Login_Page := Null_Unbounded_String;
   end Close;

   -------------------------------------------------------------------
   procedure Download (
      Session                    : in out Session_Type;
      URL                        : in     String;
      Path                       : in     String) is
   -------------------------------------------------------------------

      Partial                    : constant String := Path & ".part";

      ----------------------------------------------------------------
      procedure Delete_Partial is
      ----------------------------------------------------------------

      begin
         Delete (Partial, Ignore_Errors => True);
      end Delete_Partial;
      ----------------------------------------------------------------

   begin
      Delete_Partial;
      declare
         Reply                   : constant Http_Response := Request (
                                    Session, URL, "output = " &
                                       Config_Quote (Partial) & LF);
         pragma Unreferenced (Reply);

      begin
         if not Exists (Partial) then     -- curl makes no file if it's empty
            Write_File (Partial, "");
         end if;
         if Exists (Path) then
            Ada.Directories.Delete_File (Path);
         end if;
         Ada.Directories.Rename (Partial, Path);
      end;

   exception
      when Fault: Ada.Directories.Name_Error |
            Ada.Directories.Use_Error | IO_Failed =>
         Delete_Partial;
         raise Web_Error with "can't write " & Path & ": " &
            Ada.Exceptions.Exception_Message (Fault);
      when others =>
         Delete_Partial;
         raise;
   end Download;

   -------------------------------------------------------------------
   function Field (
      Name                       : in     String;
      Value                      : in     String
   ) return Field_Type is
   -------------------------------------------------------------------

   begin
      return (
         Name  => To_Unbounded_String (Name),
         Value => To_Unbounded_String (Value));
   end Field;

   -------------------------------------------------------------------
   overriding
   procedure Finalize (
      Session                    : in out Session_Type) is
   -------------------------------------------------------------------

   begin
      Close (Session);
   end Finalize;

   -------------------------------------------------------------------
   function Get (
      Session                    : in out Session_Type;
      URL                        : in     String
   ) return String is
   -------------------------------------------------------------------

   begin
      return To_String (Request (Session, URL).Content);
   end Get;

   -------------------------------------------------------------------
   procedure Login (
      Session                    : in out Session_Type;
      Page_URL                   : in     String;
      User                       : in     String;
      Password                   : in     String;
      User_Field                 : in     String := "";
      Password_Field             : in     String := "";
      Other_Fields               : in     Field_Array := No_Fields;
      Logged_In_Text             : in     String := "") is
   -------------------------------------------------------------------

   begin
      -- a login that fails must not leave the last one in use
      if Length (Session.Directory) > 0 then
         Delete (To_String (Session.Directory), Allow_Directories,
            Ignore_Errors => True);
         Session.Directory := Null_Unbounded_String;
      end if;
      Session.Login_Page := Null_Unbounded_String;

      declare
         Login_Page              : constant Http_Response :=
                                    Request (Session, Page_URL);
         Page_Address            : constant String :=
                                    To_String (Login_Page.URL);
         Form                    : constant Form_Type := Find_Login_Form (
                                    To_String (Login_Page.Content),
                                    User_Field, Password_Field);
         Hidden                  : Field_Array (
                                    1 .. Form.Hidden.Last_Index);
      begin
         if not Form.Found then
            raise Login_Error with "no login form found in " &
               Without_Query (Page_Address) &
               ", it may be made by JavaScript";
         elsif Length (Form.User_Field) = 0 then
            raise Login_Error with "no field for the user name found in " &
               Without_Query (Page_Address);
         end if;

         for Index in Hidden'range loop
            Hidden (Index) := Form.Hidden (Index);
         end loop;

         declare
            Action               : constant String := Absolute_URL (
                                    Page_Address, To_String (Form.Action));
         begin
            -- a page that isn't https could have had its form changed
            if not Is_Safe (Page_Address) or else not Is_Safe (Action) then
               raise Login_Error with "the password was not sent, " &
                  Without_Query (if Is_Safe (Page_Address) then
                        Action
                     else
                        Page_Address) & " is not https";
            end if;

            declare
               Reply             : constant Http_Response := Request (
                                    Session, Action, Form_Data (
                                       Hidden & Field_Array'(
                                          (Form.User_Field,
                                             To_Unbounded_String (User)),
                                          (Form.Password_Field,
                                             To_Unbounded_String (
                                                Password))) &
                                       Other_Fields));
               Content           : constant String :=
                                    To_String (Reply.Content);
            begin
               if (if Logged_In_Text /= "" then
                     Ada.Strings.Fixed.Index (Content, Logged_In_Text) = 0
                  else
                     Find_Login_Form (Content, User_Field,
                        Password_Field).Found) then
                  raise Login_Error with "login as " & User & " at " &
                     Without_Query (Page_Address) & " failed";
               end if;
            end;
         end;
         Session.Login_Page :=
            To_Unbounded_String (Without_Query (Page_Address));
      end;
   end Login;

   -------------------------------------------------------------------
   function Post (
      Session                    : in out Session_Type;
      URL                        : in     String;
      Fields                     : in     Field_Array
   ) return String is
   -------------------------------------------------------------------

   begin
      return To_String (
         Request (Session, URL, Form_Data (Fields)).Content);
   end Post;

   -------------------------------------------------------------------
   function Post_JSON (
      Session                    : in out Session_Type;
      URL                        : in     String;
      Document                   : in     String
   ) return String is
   -------------------------------------------------------------------

   begin
      if not Is_Safe (URL) then
         raise Web_Error with "nothing was sent, " & Without_Query (URL) &
            " is not https";
      end if;
      return To_String (Request (Session, URL,
         "header = ""Content-Type: application/json""" & LF &
         "data-raw = " & Config_Quote (Document) & LF).Content);
   end Post_JSON;

   -------------------------------------------------------------------
   procedure Set_Basic_Login (
      Session                    : in out Session_Type;
      Site_URL                   : in     String;
      User                       : in     String;
      Password                   : in     String) is
   -------------------------------------------------------------------

   begin
      if not Is_Safe (Site_URL) then
         raise Login_Error with Site (Site_URL) &
            " is not https, the password would be sent unprotected";
      elsif Ada.Strings.Fixed.Index (User, ":") /= 0 then
         raise Login_Error with "the user name can't have a colon";
      end if;
      Session.Basic_Site := To_Unbounded_String (Site (Site_URL));
      Session.Basic_User := To_Unbounded_String (User);
      Session.Basic_Password := To_Unbounded_String (Password);
   end Set_Basic_Login;

end Ada_Lib.Web;
