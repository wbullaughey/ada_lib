with Ada.Calendar;            use type Ada.Calendar.Time;
with Ada.Calendar.Formatting;
with Ada.Characters.Handling;
with Ada.Environment_Variables;
with Ada.Exceptions;
with Ada.Strings.Fixed;
with Ada.Unchecked_Deallocation;
with Ada_Lib.Directory;
with Ada_Lib.JSON;            use type Ada_Lib.JSON.Value_Kind;
with Ada_Lib.OS.Run;
with Ada_Lib.Sheet.Base64;
with Ada_Lib.Tools;
with Ada_Lib.Trace;           use Ada_Lib.Trace;
with GNAT.OS_Lib;

package body Ada_Lib.Sheet is

   use Ada_Lib.Tools;

   LF                            : constant Character := ASCII.LF;
   Api                           : constant String :=
                                    "https://sheets.googleapis.com/v4/" &
                                    "spreadsheets/";
   Api_Scope                     : constant String :=
                                    "https://www.googleapis.com/auth/" &
                                    "spreadsheets";
   No_Gid                        : constant := -1;

   type State_Type               is record
      References                 : Natural := 1;
      Id                         : Unbounded_String;
      Gid                        : Integer := No_Gid;
      Client_Email               : Unbounded_String;
      Private_Key                : Unbounded_String;
      Token_Uri                  : Unbounded_String;
      Token                      : Unbounded_String;
      Token_Expires              : Ada.Calendar.Time;
      Tabs_Loaded                : Boolean := False;
      Tab_Titles                 : Cell_Package.Vector;
      Tab_Gids                   : Cell_Package.Vector;
   end record;

   procedure Free is new Ada.Unchecked_Deallocation (
      State_Type, State_Access);

   -------------------------------------------------------------------
   -- the last user of State frees it
   procedure Release (
      State                      : in out State_Access) is
   -------------------------------------------------------------------

   begin
      if State /= Null then
         State.References := State.References - 1;
         if State.References = 0 then
            Free (State);
         end if;
         State := Null;
      end if;
   end Release;

   function Image (
      Value                      : in     Long_Long_Integer
   ) return String is (
      Ada.Strings.Fixed.Trim (Value'img, Ada.Strings.Left));

   function Read_Range (
      Handle                     : in     Handle_Type'class;
      Where                      : in     String;
      Format                     : in     Format_Type
   ) return Grid_Type;

   ---------------------------------------------------------------------
   --  Sign in: a signed request is exchanged for an access token
   ---------------------------------------------------------------------

   function Unix_Seconds return Long_Long_Integer is
      Epoch : constant Ada.Calendar.Time :=
        Ada.Calendar.Formatting.Time_Of (1970, 1, 1, 0.0, Time_Zone => 0);
   begin
      return Long_Long_Integer (Ada.Calendar.Clock - Epoch);
   end Unix_Seconds;

   function Sign_Rs256 (Message : String; Private_Key : String) return String
   is
      Dir       : constant String :=
        Ada_Lib.Directory.Make_Private_Directory;
      Data_File : constant String := Dir & "/jwt";
      Status    : Integer;
      --  The key goes in on standard input so it never touches the disk.
      Args      : GNAT.OS_Lib.Argument_List :=
        (new String'("dgst"), new String'("-sha256"), new String'("-binary"),
         new String'("-sign"), new String'("/dev/stdin"),
         new String'(Data_File));

      procedure Delete_Directory is
      begin
         Ada_Lib.Directory.Delete (Dir, Ada_Lib.Directory.Allow_Directories,
            Ignore_Errors => True);
      end Delete_Directory;

   begin
      Ada_Lib.Directory.Write_File (Data_File, Message);
      declare
         Signature : constant String :=
           Ada_Lib.OS.Run.Spawn (
              "openssl", Args, Private_Key, Status, Merge_Errors => False);
      begin
         for A of Args loop
            GNAT.OS_Lib.Free (A);
         end loop;
         Delete_Directory;
         if Status /= 0 or else Signature'Length = 0 then
            raise Sheet_Error with
              "openssl could not sign with the service account private key";
         end if;
         return Signature;
      end;
   exception
      when Fault: Ada_Lib.OS.Run.Failed =>
         Delete_Directory;
         raise Sheet_Error with Ada.Exceptions.Exception_Message (Fault);
      when others =>
         Delete_Directory;
         raise;
   end Sign_Rs256;

   function Error_Text (Content : String) return String is
   begin
      declare
         Doc : constant JSON.Document := JSON.Parse (Content);
         Top : constant JSON.Node := Doc.Root;
      begin
         if Doc.Has_Member (Top, "error") then
            declare
               Err : constant JSON.Node := Doc.Member (Top, "error");
            begin
               if Doc.Kind (Err) = JSON.Object_Value then
                  return Doc.Member_Text (Err, "message", "unknown error");
               end if;
               return Doc.Text (Err) & " "
                 & Doc.Member_Text (Top, "error_description");
            end;
         end if;
      end;
      return Content (Content'First .. Integer'Min (Content'Last,
                                                    Content'First + 300));
   exception
      when JSON.Json_Error =>
         return Content (Content'First .. Integer'Min (Content'Last,
                                                       Content'First + 300));
   end Error_Text;

   function Access_Token (State : State_Access) return String is
      use JSON;

      --  Signs a fresh JWT and posts it to the token endpoint.
      function Exchange return Http_Response is
         Now      : constant Long_Long_Integer := Unix_Seconds;
         Header   : constant String :=
           Base64.Encode_Url ("{""alg"":""RS256"",""typ"":""JWT""}");
         Claims   : constant String := Base64.Encode_Url
           ("{""iss"":" & Quote (To_String (State.Client_Email))
            & ",""scope"":" & Quote (Api_Scope)
            & ",""aud"":" & Quote (To_String (State.Token_Uri))
            & ",""iat"":" & Image (Now)
            & ",""exp"":" & Image (Now + 3600) & "}");
         Unsigned : constant String := Header & "." & Claims;
         Jwt      : constant String := Unsigned & "."
           & Base64.Encode_Url
               (Sign_Rs256 (Unsigned, To_String (State.Private_Key)));
      begin
         return Curl_Http
           ("url = " & Config_Quote (To_String (State.Token_Uri)) & LF
            & "data-raw = " & Config_Quote
                ("grant_type=urn%3Aietf%3Aparams%3Aoauth%3Agrant-type"
                 & "%3Ajwt-bearer&assertion=" & Jwt) & LF);
      end Exchange;
   begin
      if Length (State.Token) > 0
        and then Ada.Calendar.Clock < State.Token_Expires
      then
         return To_String (State.Token);
      end if;

      declare
         Reply : Http_Response := Exchange;
      begin
         if Reply.Status /= 200 then
            --  Google has rejected a signature that looked right, and
            --  this has happened now and then. Try once more with a new
            --  timestamp, after a pause so the JWT differs.
            delay 2.0;
            Reply := Exchange;
         end if;
         if Reply.Status /= 200 then
            raise Sheet_Error with
              "Google sign-in failed (HTTP" & Natural'Image (Reply.Status)
              & "): " & Error_Text (To_String (Reply.Content));
         end if;
         declare
            Doc     : constant Document := Parse (To_String (Reply.Content));
            Seconds : constant Integer :=
              Integer'Value (Doc.Member_Text (Doc.Root, "expires_in", "3600"));
         begin
            State.Token := To_Unbounded_String
              (Doc.Text (Doc.Member (Doc.Root, "access_token")));
            --  Renew five minutes early.
            State.Token_Expires :=
              Ada.Calendar.Clock + Duration (Integer'Max (Seconds - 300, 60));
            return To_String (State.Token);
         end;
      end;
   end Access_Token;

   ---------------------------------------------------------------------
   --  Requests to Google
   ---------------------------------------------------------------------

   function Call_Api
     (State     : State_Access;
      Method    : String;
      Url       : String;
      Json_Body : String := "") return JSON.Document
   is
      function Attempt return Http_Response is
         Config : Unbounded_String := To_Unbounded_String
           ("url = " & Config_Quote (Url) & LF
            & "header = " & Config_Quote
                ("Authorization: Bearer " & Access_Token (State)) & LF);
      begin
         if Method /= "GET" then
            Append (Config,
                    "request = " & Config_Quote (Method) & LF
                    & "header = ""Content-Type: application/json""" & LF
                    & "data-raw = " & Config_Quote (Json_Body) & LF);
         end if;
         return Curl_Http (To_String (Config));
      end Attempt;

      Too_Many_Requests : constant := 429;

      Pause  : Duration := 5.0;
      Reply  : Http_Response;
      Waited : Duration := 0.0;
   begin
      Reply := Attempt;    --  here so its exceptions are handled below
      if Reply.Status = 401 then
         --  The token was revoked or expired early; get a new one once.
         State.Token := Null_Unbounded_String;
         Reply := Attempt;
      end if;

      --  Google did nothing with the request, so it is safe to repeat, even
      --  a write. The allowance is renewed every minute.
      while Reply.Status = Too_Many_Requests
        and then Waited < Maximum_Quota_Wait
      loop
         Pause := Duration'Min (Pause, Maximum_Quota_Wait - Waited);
         Log_Here (Debug, "too many requests, wait" & Pause'Image);
         delay Pause;
         Waited := Waited + Pause;
         Pause := Duration'Min (Pause * 2, 30.0);
         Reply := Attempt;
      end loop;
      if Reply.Status not in 200 .. 299 then
         raise Sheet_Error with
           "Google Sheets request failed (HTTP" & Natural'Image (Reply.Status)
           & "): " & Error_Text (To_String (Reply.Content));
      end if;
      return JSON.Parse (To_String (Reply.Content));
   exception
      when E : Tool_Error | Ada_Lib.Directory.IO_Failed
         | JSON.Json_Error =>
         raise Sheet_Error with Ada.Exceptions.Exception_Message (E);
   end Call_Api;

   ---------------------------------------------------------------------
   --  Sheets
   ---------------------------------------------------------------------

   -------------------------------------------------------------------
   -- raises Sheet_Error if the handle isn't open
   function Check (
      Handle                     : in     Handle_Type'class
   ) return State_Access is
   -------------------------------------------------------------------

   begin
      if Handle.State = Null then
         raise Sheet_Error with "the sheet is not open";
      end if;
      return Handle.State;
   end Check;

   -------------------------------------------------------------------
   -- raises Sheet_Error if the spreadsheet isn't open
   function Check (
      Spreadsheet                : in     Spreadsheet_Type'class
   ) return State_Access is
   -------------------------------------------------------------------

   begin
      if Spreadsheet.State = Null then
         raise Sheet_Error with "the spreadsheet is not open";
      end if;
      return Spreadsheet.State;
   end Check;

   -------------------------------------------------------------------
   function Cell (
      Grid                       : in     Grid_Type;
      Row                        : in     Row_Type;
      Column                     : in     Column_Type
   ) return String is
   -------------------------------------------------------------------

   begin
      return (if Column > Column_Count (Grid, Row) then
            ""
         else
            To_String (Grid.Rows (Row) (Column)));
   end Cell;

   -------------------------------------------------------------------
   procedure Close (
      Handle                     : in out Handle_Type) is
   -------------------------------------------------------------------

   begin
      Release (Handle.State);
   end Close;

   -------------------------------------------------------------------
   function Column_Count (
      Grid                       : in     Grid_Type;
      Row                        : in     Row_Type
   ) return Natural is
   -------------------------------------------------------------------

   begin
      return (if Row > Grid.Rows.Last_Index then
            0
         else
            Grid.Rows (Row).Last_Index);
   end Column_Count;

   -------------------------------------------------------------------
   overriding
   procedure Finalize (
      Handle                     : in out Handle_Type) is
   -------------------------------------------------------------------

   begin
      Release (Handle.State);
   end Finalize;

   -------------------------------------------------------------------
   overriding
   procedure Finalize (
      Spreadsheet                : in out Spreadsheet_Type) is
   -------------------------------------------------------------------

   begin
      Release (Spreadsheet.State);
   end Finalize;

   -------------------------------------------------------------------
   -- reads the list of tabs the first time it is needed
   procedure Load_Tabs (
      State                      : in     State_Access) is
   -------------------------------------------------------------------

      use Ada_Lib.JSON;

   begin
      if State.Tabs_Loaded then
         return;
      end if;

      declare
         Doc                     : constant JSON.Document := Call_Api (
                                    State, "GET",
                                    Api & To_String (State.Id) & "?fields=" &
                                    Percent_Encode (
                                       "sheets.properties(sheetId,title)"));
      begin
         if Doc.Has_Member (Doc.Root, "sheets") then
            declare
               List              : constant Node :=
                                    Doc.Member (Doc.Root, "sheets");
            begin
               for Index in 1 .. Doc.Length (List) loop
                  declare
                     Properties  : constant Node := Doc.Member (
                                    Doc.Element (List, Index), "properties");
                  begin
                     State.Tab_Titles.Append (To_Unbounded_String (
                        Doc.Member_Text (Properties, "title")));
                     State.Tab_Gids.Append (To_Unbounded_String (
                        Doc.Member_Text (Properties, "sheetId", "0")));
                  end;
               end loop;
            end;
         end if;
      end;
      State.Tabs_Loaded := True;
   end Load_Tabs;

   -------------------------------------------------------------------
   -- finds the tab to use and checks that it exists
   function Find_Tab (
      State                      : in     State_Access;
      Tab                        : in     String
   ) return Unbounded_String is
   -------------------------------------------------------------------

   begin
      Load_Tabs (State);
      for Index in 1 .. State.Tab_Titles.Last_Index loop
         if (if Tab /= "" then
               State.Tab_Titles (Index) = Tab
            else
               State.Gid = No_Gid or else
               State.Tab_Gids (Index) =
                  Image (Long_Long_Integer (State.Gid))) then
            return State.Tab_Titles (Index);
         end if;
      end loop;

      raise Sheet_Error with (if Tab /= "" then
            "the spreadsheet has no tab named """ & Tab & """"
         else
            "the spreadsheet has no tab for the gid in the URL");
   end Find_Tab;

   -------------------------------------------------------------------
   function Is_Open (
      Handle                     : in     Handle_Type
   ) return Boolean is
   -------------------------------------------------------------------

   begin
      return Handle.State /= Null;
   end Is_Open;

   -------------------------------------------------------------------
   procedure Parse_URL (
      URL                        : in     String;
      Id                         :    out Unbounded_String;
      Gid                        :    out Integer) is
   -------------------------------------------------------------------

      use Ada.Strings.Fixed;

      Text                       : constant String :=
                                    Trim (URL, Ada.Strings.Both);
      Gid_Start                  : constant Natural := Index (Text, "gid=");
      Id_Mark                    : constant Natural := Index (Text, "/d/");
      First                      : constant Positive :=
                                    (if Id_Mark = 0 then
                                       Text'first
                                    else
                                       Id_Mark + 3);
      Last                       : Natural := First - 1;

   begin
      while Last < Text'last and then
            Text (Last + 1) in 'A' .. 'Z' | 'a' .. 'z' | '0' .. '9' |
               '-' | '_' loop
         Last := Last + 1;
      end loop;

      if Last < First or else
            (Last < Text'last and then (
               Id_Mark = 0 or else
               Text (Last + 1) not in '/' | '?' | '#')) then
         raise Sheet_Error with "not a Google Sheets URL: """ & URL & """";
      end if;
      Id := To_Unbounded_String (Text (First .. Last));

      Gid := No_Gid;
      if Gid_Start /= 0 then
         Last := Gid_Start + 3;
         while Last < Text'last and then Text (Last + 1) in '0' .. '9' loop
            Last := Last + 1;
         end loop;
         if Last > Gid_Start + 3 then
            Gid := Integer'value (Text (Gid_Start + 4 .. Last));
         end if;
      end if;

   exception
      when Constraint_Error =>
         raise Sheet_Error with "bad gid in URL """ & URL & """";
   end Parse_URL;

   -------------------------------------------------------------------
   -- reads the key file, makes no requests
   function New_State (
      URL                        : in     String;
      Credentials_File           : in     String
   ) return State_Access is
   -------------------------------------------------------------------

      use Ada_Lib.JSON;

      Key_Path                   : constant String :=
                                    (if Credentials_File /= "" then
                                       Credentials_File
                                    else
                                       Ada.Environment_Variables.Value (
                                          "GOOGLE_APPLICATION_CREDENTIALS",
                                          ""));
      State                      : State_Access := new State_Type;

   begin
      Parse_URL (URL, State.Id, State.Gid);
      if Key_Path = "" then
         raise Sheet_Error with
            "no service account key: set GOOGLE_APPLICATION_CREDENTIALS";
      end if;

      declare
         Doc                     : constant Document :=
                                    Parse (Ada_Lib.Directory.Read_File (
                                       Key_Path));
      begin
         if Doc.Member_Text (Doc.Root, "type") /= "service_account" then
            raise Sheet_Error with
               Key_Path & " is not a service account key file";
         end if;
         State.Client_Email := To_Unbounded_String (
            Doc.Member_Text (Doc.Root, "client_email"));
         State.Private_Key := To_Unbounded_String (
            Doc.Member_Text (Doc.Root, "private_key"));
         State.Token_Uri := To_Unbounded_String (
            Doc.Member_Text (Doc.Root, "token_uri",
               "https://oauth2.googleapis.com/token"));
      end;
      return State;

   exception
      when Fault: Ada_Lib.Directory.IO_Failed | JSON_Error =>
         Release (State);
         raise Sheet_Error with "cannot load " & Key_Path & ": " &
            Ada.Exceptions.Exception_Message (Fault);
      when others =>
         Release (State);
         raise;
   end New_State;

   -------------------------------------------------------------------
   procedure Open (
      Handle                     : in out Handle_Type;
      URL                        : in     String;
      Tab                        : in     String := "";
      Credentials_File           : in     String := "") is
   -------------------------------------------------------------------

      State                      : State_Access := Null;

   begin
      Log_In (Debug, "URL " & URL & " tab " & Tab);
      Handle.Close;
      State := New_State (URL, Credentials_File);
      Handle.Tab := Find_Tab (State, Tab);
      Handle.State := State;
      Log_Out (Debug, "opened tab " & To_String (Handle.Tab));

   exception
      when Fault: others =>
         Trace_Exception (Debug, Fault);
         Release (State);
         raise;
   end Open;

   -------------------------------------------------------------------
   function Open (
      URL                        : in     String;
      Credentials_File           : in     String := ""
   ) return Spreadsheet_Type is
   -------------------------------------------------------------------

   begin
      Log_Here (Debug, "URL " & URL);
      return Spreadsheet         : Spreadsheet_Type do
         Spreadsheet.State := New_State (URL, Credentials_File);
      end return;
   end Open;

   -------------------------------------------------------------------
   function Open (
      Spreadsheet                : in     Spreadsheet_Type'class;
      Tab                        : in     String := ""
   ) return Handle_Type is
   -------------------------------------------------------------------

   begin
      Log_Here (Debug, "tab " & Tab);
      return Handle              : Handle_Type do
         Handle.Tab := Find_Tab (Check (Spreadsheet), Tab);
         Handle.State := Spreadsheet.State;
         Handle.State.References := Handle.State.References + 1;
      end return;
   end Open;

   -------------------------------------------------------------------
   -- 'Tab Name' with quotes in it doubled, as Google's ranges require
   function Quoted_Tab (
      Handle                     : in     Handle_Type'class
   ) return String is
   -------------------------------------------------------------------

      Result                     : Unbounded_String :=
                                    To_Unbounded_String ("'");
   begin
      for Letter of To_String (Handle.Tab) loop
         if Letter = ''' then
            Append (Result, "''");
         else
            Append (Result, Letter);
         end if;
      end loop;
      return To_String (Result) & "'";
   end Quoted_Tab;

   -------------------------------------------------------------------
   function Read (
      Handle                     : in     Handle_Type;
      Row                        : in     Row_Type;
      Column                     : in     Column_Type;
      Format                     : in     Format_Type := Formatted
   ) return String is
   -------------------------------------------------------------------

   begin
      return Cell (Read_Range (Handle,
         "!" & To_Letters (Column) & Image (Long_Long_Integer (Row)),
         Format), 1, 1);
   end Read;

   -------------------------------------------------------------------
   function Read (
      Handle                     : in     Handle_Type;
      Row                        : in     Row_Type;
      Column                     : in     String;
      Format                     : in     Format_Type := Formatted
   ) return String is
   -------------------------------------------------------------------

   begin
      return Handle.Read (Row, To_Column (Column), Format);
   end Read;

   -------------------------------------------------------------------
   function Read_All (
      Handle                     : in     Handle_Type;
      Format                     : in     Format_Type := Formatted
   ) return Grid_Type is
   -------------------------------------------------------------------

   begin
      return Read_Range (Handle, "", Format);
   end Read_All;

   -------------------------------------------------------------------
   function Read_Array (
      Handle                     : in     Handle_Type;
      Row                        : in     Row_Type;
      First_Column               : in     Column_Type;
      Count                      : in     Natural := 0;
      Format                     : in     Format_Type := Formatted
   ) return Value_Array is
   -------------------------------------------------------------------

      Number                     : constant String :=
                                    Image (Long_Long_Integer (Row));
   begin
      -- the whole row is read, so its length doesn't need to be known
      return Slice (
         Read_Range (Handle, "!" & Number & ":" & Number, Format),
         1, First_Column, Count);
   end Read_Array;

   -------------------------------------------------------------------
   -- Where is added to the name of the tab, "" is the whole tab
   function Read_Range (
      Handle                     : in     Handle_Type'class;
      Where                      : in     String;
      Format                     : in     Format_Type
   ) return Grid_Type is
   -------------------------------------------------------------------

      use Ada_Lib.JSON;

      State                      : constant State_Access := Check (Handle);
      Doc                        : constant Document := Call_Api (
                                    State, "GET",
                                    Api & To_String (State.Id) & "/values/" &
                                    Percent_Encode (
                                       Quoted_Tab (Handle) & Where) &
                                    "?majorDimension=ROWS" &
                                    (case Format is
                                       when Formatted =>
                                          "&valueRenderOption=" &
                                          "FORMATTED_VALUE",
                                       when Unformatted =>
                                          "&valueRenderOption=" &
                                          "UNFORMATTED_VALUE" &
                                          "&dateTimeRenderOption=" &
                                          "SERIAL_NUMBER",
                                       when Formula =>
                                          "&valueRenderOption=FORMULA"));
      Result                     : Grid_Type;

   begin
      Log_Here (Debug, "read " & To_String (Handle.Tab) & Where);
      if Doc.Has_Member (Doc.Root, "values") then
         declare
            Rows                 : constant Node :=
                                    Doc.Member (Doc.Root, "values");
         begin
            for Row in 1 .. Doc.Length (Rows) loop
               declare
                  Cells          : Cell_Package.Vector;
                  Row_Node       : constant Node := Doc.Element (Rows, Row);

               begin
                  for Column in 1 .. Doc.Length (Row_Node) loop
                     declare
                        Item     : constant Node :=
                                    Doc.Element (Row_Node, Column);
                        Text     : constant String := Doc.Text (Item);

                     begin
                        Cells.Append (To_Unbounded_String (
                           (if Doc.Kind (Item) = Boolean_Value then
                              Ada.Characters.Handling.To_Upper (Text)
                           else
                              Text)));
                     end;
                  end loop;
                  Result.Rows.Append (Cells);
               end;
            end loop;
         end;
      end if;
      return Result;
   end Read_Range;

   -------------------------------------------------------------------
   function Row_Count (
      Grid                       : in     Grid_Type
   ) return Natural is
   -------------------------------------------------------------------

   begin
      return Grid.Rows.Last_Index;
   end Row_Count;

   -------------------------------------------------------------------
   function Slice (
      Grid                       : in     Grid_Type;
      Row                        : in     Row_Type;
      First_Column               : in     Column_Type;
      Count                      : in     Natural := 0
   ) return Value_Array is
   -------------------------------------------------------------------

      Columns                    : constant Natural :=
                                    Column_Count (Grid, Row);
      Length                     : Natural :=
                                    (if Count > 0 then
                                       Count
                                    else
                                       Integer'max (
                                          0, Columns - First_Column + 1));
   begin
      if Count = 0 then -- cells can hold empty text, leave them off the end
         while Length > 0 and then
               Cell (Grid, Row, First_Column + Length - 1) = "" loop
            Length := Length - 1;
         end loop;
      end if;

      return Result              : Value_Array (1 .. Length) do
         for Index in Result'range loop
            if First_Column + Index - 1 <= Columns then
               Result (Index) := Grid.Rows (Row) (First_Column + Index - 1);
            end if;
         end loop;
      end return;
   end Slice;

   -------------------------------------------------------------------
   function Spreadsheet_Id (
      Spreadsheet                : in     Spreadsheet_Type
   ) return String is
   -------------------------------------------------------------------

   begin
      return To_String (Check (Spreadsheet).Id);
   end Spreadsheet_Id;

   -------------------------------------------------------------------
   function Tab_Name (
      Handle                     : in     Handle_Type
   ) return String is
   -------------------------------------------------------------------

      Ignore                     : State_Access;

   begin
      Ignore := Check (Handle);
      return To_String (Handle.Tab);
   end Tab_Name;

   -------------------------------------------------------------------
   function To_Column (
      Letters                    : in     String
   ) return Column_Type is
   -------------------------------------------------------------------

      use Ada.Characters.Handling;

      Result                     : Natural := 0;
      Trimmed                    : constant String :=
                                    Ada.Strings.Fixed.Trim (
                                       Letters, Ada.Strings.Both);
   begin
      if Trimmed'length not in 1 .. 3 or else (
            for some Letter of Trimmed =>
               Letter not in 'A' .. 'Z' | 'a' .. 'z') then
         raise Sheet_Error with
            """" & Letters & """ is not the letters of a column";
      end if;

      for Letter of Trimmed loop
         Result := Result * 26 + Character'pos (To_Upper (Letter)) -
            Character'pos ('A') + 1;
      end loop;
      return Result;
   end To_Column;

   -------------------------------------------------------------------
   function To_Letters (
      Column                     : in     Column_Type
   ) return String is
   -------------------------------------------------------------------

      Remaining                  : Natural := Column;
      Result                     : Unbounded_String;

   begin
      while Remaining > 0 loop
         Result := Character'val (
            Character'pos ('A') + (Remaining - 1) mod 26) & Result;
         Remaining := (Remaining - 1) / 26;
      end loop;
      return To_String (Result);
   end To_Letters;

   -------------------------------------------------------------------
   function To_Update (
      Row                        : in     Row_Type;
      First_Column               : in     Column_Type;
      Values                     : in     Value_Array
   ) return Update_Type is
   -------------------------------------------------------------------

   begin
      return Result              : Update_Type := (
            Row            => Row,
            First_Column   => First_Column,
            Values         => <>) do
         for Value of Values loop
            Result.Values.Append (Value);
         end loop;
      end return;
   end To_Update;

   -------------------------------------------------------------------
   procedure Write (
      Handle                     : in     Handle_Type;
      Row                        : in     Row_Type;
      Column                     : in     Column_Type;
      Value                      : in     String;
      Input                      : in     Input_Type := As_Typed) is
   -------------------------------------------------------------------

   begin
      Handle.Write_Array (Row, Column,
         (1 => To_Unbounded_String (Value)), Input);
   end Write;

   -------------------------------------------------------------------
   procedure Write (
      Handle                     : in     Handle_Type;
      Row                        : in     Row_Type;
      Column                     : in     String;
      Value                      : in     String;
      Input                      : in     Input_Type := As_Typed) is
   -------------------------------------------------------------------

   begin
      Handle.Write (Row, To_Column (Column), Value, Input);
   end Write;

   -------------------------------------------------------------------
   procedure Write_Array (
      Handle                     : in     Handle_Type;
      Row                        : in     Row_Type;
      First_Column               : in     Column_Type;
      Values                     : in     Value_Array;
      Input                      : in     Input_Type := As_Typed) is
   -------------------------------------------------------------------

   begin
      Write_Updates (Handle,
         (1 => To_Update (Row, First_Column, Values)), Input);
   end Write_Array;

   -------------------------------------------------------------------
   -- the sheetId of the handle's tab, which deleteDimension needs: a tab is
   -- opened by name, and a name is a range rather than a sheet
   function Tab_Gid (
      Handle                     : in     Handle_Type'class
   ) return String is
   -------------------------------------------------------------------

      State                      : constant State_Access := Check (Handle);

   begin
      Load_Tabs (State);
      for Index in 1 .. State.Tab_Titles.Last_Index loop
         if State.Tab_Titles (Index) = Handle.Tab then
            return To_String (State.Tab_Gids (Index));
         end if;
      end loop;
      raise Sheet_Error with "the spreadsheet has no tab named """ &
         To_String (Handle.Tab) & """";
   end Tab_Gid;

   -------------------------------------------------------------------
   procedure Delete_Rows (
      Handle                     : in     Handle_Type;
      Row                        : in     Row_Type;
      Count                      : in     Positive := 1) is
   -------------------------------------------------------------------

      State                      : constant State_Access := Check (Handle);
      -- the API counts rows from 0, and takes the end of a range as one past
      -- its last row
      First                      : constant Long_Long_Integer :=
                                    Long_Long_Integer (Row) - 1;

   begin
      Log_Here (Debug, "delete" & Count'Image & " row(s) of " &
         To_String (Handle.Tab) & " at" & Row'Image);
      declare
         Doc                     : constant JSON.Document := Call_Api (
                                    State, "POST",
                                    Api & To_String (State.Id) &
                                       ":batchUpdate",
                                    "{""requests"":[{""deleteDimension"":" &
                                    "{""range"":{""sheetId"":" &
                                    Tab_Gid (Handle) &
                                    ",""dimension"":""ROWS""," &
                                    """startIndex"":" & Image (First) &
                                    ",""endIndex"":" &
                                    Image (First +
                                       Long_Long_Integer (Count)) &
                                    "}}}]}");
         pragma Unreferenced (Doc);
      begin
         Null;
      end;
   end Delete_Rows;
   -------------------------------------------------------------------
   procedure Delete_Columns (
      Handle                     : in     Handle_Type;
      Column                     : in     Column_Type;
      Count                      : in     Positive := 1) is
   -------------------------------------------------------------------

      State                      : constant State_Access := Check (Handle);
      -- the API counts columns from 0, and takes the end of a range as one
      -- past its last column
      First                      : constant Long_Long_Integer :=
                                    Long_Long_Integer (Column) - 1;

   begin
      Log_Here (Debug, "delete" & Count'Image & " column(s) of " &
         To_String (Handle.Tab) & " at" & Column'Image);
      declare
         Doc                     : constant JSON.Document := Call_Api (
                                    State, "POST",
                                    Api & To_String (State.Id) &
                                       ":batchUpdate",
                                    "{""requests"":[{""deleteDimension"":" &
                                    "{""range"":{""sheetId"":" &
                                    Tab_Gid (Handle) &
                                    ",""dimension"":""COLUMNS""," &
                                    """startIndex"":" & Image (First) &
                                    ",""endIndex"":" &
                                    Image (First +
                                       Long_Long_Integer (Count)) &
                                    "}}}]}");
         pragma Unreferenced (Doc);
      begin
         Null;
      end;
   end Delete_Columns;

   -------------------------------------------------------------------
   procedure Insert_Columns (
      Handle                     : in     Handle_Type;
      Column                     : in     Column_Type;
      Count                      : in     Positive := 1) is
   -------------------------------------------------------------------

      State                      : constant State_Access := Check (Handle);
      First                      : constant Long_Long_Integer :=
                                    Long_Long_Integer (Column) - 1;

   begin
      Log_Here (Debug, "insert" & Count'Image & " column(s) in " &
         To_String (Handle.Tab) & " at" & Column'Image);
      declare
         -- inheritFromBefore takes the new columns' look from the column to
         -- their left, which is what keeps the checkboxes and the date
         -- format of a rolled schedule. It cannot be used at column 1, which
         -- has nothing to its left, so there the sheet's own default is
         -- taken instead.
         Doc                     : constant JSON.Document := Call_Api (
                                    State, "POST",
                                    Api & To_String (State.Id) &
                                       ":batchUpdate",
                                    "{""requests"":[{""insertDimension"":" &
                                    "{""range"":{""sheetId"":" &
                                    Tab_Gid (Handle) &
                                    ",""dimension"":""COLUMNS""," &
                                    """startIndex"":" & Image (First) &
                                    ",""endIndex"":" &
                                    Image (First +
                                       Long_Long_Integer (Count)) &
                                    "},""inheritFromBefore"":" &
                                    (if Column > 1 then "true" else "false") &
                                    "}}]}");
         pragma Unreferenced (Doc);
      begin
         Null;
      end;
   end Insert_Columns;
   -------------------------------------------------------------------
   procedure Set_Checkboxes (
      Handle                     : in     Handle_Type;
      Column                     : in     Column_Type;
      First_Row                  : in     Row_Type;
      Last_Row                   : in     Row_Type) is
   -------------------------------------------------------------------

      State                      : constant State_Access := Check (Handle);
      -- the API counts from 0 and takes the end of a range as one past its
      -- last row or column
      First                      : constant Long_Long_Integer :=
                                    Long_Long_Integer (First_Row) - 1;
      Column_Index               : constant Long_Long_Integer :=
                                    Long_Long_Integer (Column) - 1;

   begin
      Log_Here (Debug, "checkboxes in " & To_String (Handle.Tab) &
         " column" & Column'Image & " rows" & First_Row'Image & " .." &
         Last_Row'Image);
      declare
         Doc                     : constant JSON.Document := Call_Api (
                                    State, "POST",
                                    Api & To_String (State.Id) &
                                       ":batchUpdate",
                                    "{""requests"":[{""setDataValidation"":" &
                                    "{""range"":{""sheetId"":" &
                                    Tab_Gid (Handle) &
                                    ",""startRowIndex"":" & Image (First) &
                                    ",""endRowIndex"":" &
                                    Image (Long_Long_Integer (Last_Row)) &
                                    ",""startColumnIndex"":" &
                                    Image (Column_Index) &
                                    ",""endColumnIndex"":" &
                                    Image (Column_Index + 1) &
                                    "},""rule"":{""condition"":" &
                                    "{""type"":""BOOLEAN""}," &
                                    """showCustomUi"":true}}}]}");
         pragma Unreferenced (Doc);
      begin
         Null;
      end;
   end Set_Checkboxes;



   -------------------------------------------------------------------
   procedure Write_Updates (
      Handle                     : in     Handle_Type'class;
      Updates                    : in     Update_Array;
      Input                      : in     Input_Type) is
   -------------------------------------------------------------------

      State                      : constant State_Access := Check (Handle);
      Data                       : Unbounded_String;

   begin
      for Update of Updates loop
         if not Update.Values.Is_Empty then
            declare
               Last_Column       : constant Positive :=
                                    Update.First_Column +
                                    Update.Values.Last_Index - 1;
               Number            : constant String :=
                                    Image (Long_Long_Integer (Update.Row));
               Cells             : Unbounded_String;

            begin
               if Last_Column > Column_Type'last then
                  raise Sheet_Error with "too many values for the row";
               end if;

               for Value of Update.Values loop
                  Append (Cells, (if Length (Cells) = 0 then "" else ",") &
                     JSON.Quote (To_String (Value)));
               end loop;

               Append (Data, (if Length (Data) = 0 then "" else ",") &
                  "{""range"":" & JSON.Quote (Quoted_Tab (Handle) & "!" &
                     To_Letters (Update.First_Column) & Number & ":" &
                     To_Letters (Last_Column) & Number) &
                  ",""values"":[[" & To_String (Cells) & "]]}");
               Log_Here (Debug, "write " & To_String (Handle.Tab) & " row " &
                  Number & " column " & To_Letters (Update.First_Column));
            end;
         end if;
      end loop;

      if Length (Data) > 0 then
         declare
            Doc                  : constant JSON.Document := Call_Api (
                                    State, "POST",
                                    Api & To_String (State.Id) &
                                       "/values:batchUpdate",
                                    "{""valueInputOption"":""" &
                                    (case Input is
                                       when As_Typed => "USER_ENTERED",
                                       when Literal => "RAW") &
                                    """,""data"":[" & To_String (Data) &
                                    "]}");
            pragma Unreferenced (Doc);
         begin
            Null;
         end;
      end if;
   end Write_Updates;

end Ada_Lib.Sheet;
