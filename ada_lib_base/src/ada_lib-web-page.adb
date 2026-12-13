with Ada.Characters.Handling; use Ada.Characters.Handling;
with Ada.Strings.Fixed;       use Ada.Strings.Fixed;

package body Ada_Lib.Web.Page is

   subtype Space_Type            is Character with
                                    Static_Predicate => Space_Type in
                                       ' ' | ASCII.HT | ASCII.LF | ASCII.FF |
                                       ASCII.CR;

   -------------------------------------------------------------------
   function Absolute_URL (
      Base                       : in     String;
      Reference                  : in     String
   ) return String is
   -------------------------------------------------------------------

      Page                       : constant String := Without_Query (Base);
      Root                       : constant String := Site (Base);
      Link                       : constant String :=
                                    Trim (Reference, Ada.Strings.Both);
      Lower                      : constant String := To_Lower (Link);

   begin
      if Link = "" then
         return Base;
      elsif Index (Lower, "http://") = Lower'first or else
            Index (Lower, "https://") = Lower'first then
         return Link;
      elsif Index (Link, "//") = Link'first then
         return Root (Root'first .. Index (Root, ":")) & Link;
      end if;

      case Link (Link'first) is
         when '/' =>
            return Root & Link;
         when '?' =>
            return Page & Link;
         when '#' =>
            return Base;
         when others =>
            -- curl takes care of "./" and "../"
            if Page'length = Root'length then
               return Root & "/" & Link;
            end if;
            return Page (Page'first .. Index (
               Page, "/", Ada.Strings.Backward)) & Link;
      end case;
   end Absolute_URL;

   -------------------------------------------------------------------
   -- value of an attribute of Tag, the text between "<" and ">". Present
   -- is False if it doesn't have the attribute
   procedure Attribute (
      Tag                        : in     String;
      Name                       : in     String;
      Present                    :    out Boolean;
      Value                      :    out Unbounded_String) is
   -------------------------------------------------------------------

      First                      : Positive;
      Position                   : Positive := Tag'first;

      ----------------------------------------------------------------
      procedure Skip_Spaces is
      ----------------------------------------------------------------

      begin
         while Position <= Tag'last and then
               Tag (Position) in Space_Type | '/' loop
            Position := Position + 1;
         end loop;
      end Skip_Spaces;
      ----------------------------------------------------------------

   begin
      Present := False;
      Value := Null_Unbounded_String;

      -- the name of the tag
      while Position <= Tag'last and then
            Tag (Position) not in Space_Type | '/' loop
         Position := Position + 1;
      end loop;

      loop
         Skip_Spaces;
         exit when Position > Tag'last;

         First := Position;
         Position := Position + 1;        -- always moves on
         while Position <= Tag'last and then
               Tag (Position) not in Space_Type | '/' | '=' loop
            Position := Position + 1;
         end loop;
         Present := To_Lower (Tag (First .. Position - 1)) = Name;

         while Position <= Tag'last and then
               Tag (Position) in Space_Type loop
            Position := Position + 1;
         end loop;

         if Position <= Tag'last and then Tag (Position) = '=' then
            Position := Position + 1;
            while Position <= Tag'last and then
                  Tag (Position) in Space_Type loop
               Position := Position + 1;
            end loop;

            if Position <= Tag'last and then Tag (Position) in '"' | ''' then
               declare
                  Quote          : constant Character := Tag (Position);

               begin
                  Position := Position + 1;
                  First := Position;
                  while Position <= Tag'last and then
                        Tag (Position) /= Quote loop
                     Position := Position + 1;
                  end loop;
               end;
            else
               First := Position;
               while Position <= Tag'last and then
                     Tag (Position) not in Space_Type loop
                  Position := Position + 1;
               end loop;
            end if;

            if Present then
               Value := To_Unbounded_String (
                  Decode (Tag (First .. Position - 1)));
            end if;
            Position := Position + 1;     -- the quote or space
         end if;
         exit when Present;
      end loop;
   end Attribute;

   -------------------------------------------------------------------
   function Attribute (
      Tag                        : in     String;
      Name                       : in     String
   ) return String is
   -------------------------------------------------------------------

      Present                    : Boolean;
      Value                      : Unbounded_String;

   begin
      Attribute (Tag, Name, Present, Value);
      return To_String (Value);
   end Attribute;

   -------------------------------------------------------------------
   function UTF_8 (
      Code                       : in     Natural
   ) return String is
   -------------------------------------------------------------------

      ----------------------------------------------------------------
      function Tail (
         Shift                   : in     Positive
      ) return Character is (
         Character'val (16#80# + Code / Shift mod 64));
      ----------------------------------------------------------------

   begin
      return (if Code < 16#80# then
            (1 => Character'val (Code))
         elsif Code < 16#800# then
            Character'val (16#C0# + Code / 64) & Tail (1)
         elsif Code < 16#1_0000# then
            Character'val (16#E0# + Code / 4096) & Tail (64) & Tail (1)
         else
            Character'val (16#F0# + Code / 262_144) & Tail (4096) &
            Tail (64) & Tail (1));
   end UTF_8;

   -------------------------------------------------------------------
   function Decode (
      Text                       : in     String
   ) return String is
   -------------------------------------------------------------------

      ----------------------------------------------------------------
      -- "" if Name isn't known
      function Character_Of (
         Name                    : in     String
      ) return String is
      ----------------------------------------------------------------

         Code                    : Natural;

      begin
         if Name = "amp" then
            return "&";
         elsif Name = "quot" then
            return """";
         elsif Name = "apos" then
            return "'";
         elsif Name = "lt" then
            return "<";
         elsif Name = "gt" then
            return ">";
         elsif Name = "nbsp" then
            return UTF_8 (160);
         elsif Name'length in 2 .. 8 and then Name (Name'first) = '#' then
            Code := (if Name (Name'first + 1) in 'x' | 'X' then
                  Natural'value ("16#" &
                     Name (Name'first + 2 .. Name'last) & "#")
               else
                  Natural'value (Name (Name'first + 1 .. Name'last)));
            return (if Code in 1 .. 16#10_FFFF# then UTF_8 (Code) else "");
         end if;
         return "";

      exception
         when Constraint_Error =>
            return "";
      end Character_Of;
      ----------------------------------------------------------------

      Position                   : Positive := Text'first;
      Result                     : Unbounded_String;
      Stop                       : Natural;

   begin
      while Position <= Text'last loop
         Stop := (if Text (Position) = '&' then
               Index (Text (Position .. Text'last), ";")
            else
               0);
         declare
            Decoded              : constant String := (if Stop = 0 then
                                       ""
                                    else
                                       Character_Of (
                                          Text (Position + 1 .. Stop - 1)));
         begin
            if Decoded = "" then
               Append (Result, Text (Position));
               Position := Position + 1;
            else
               Append (Result, Decoded);
               Position := Stop + 1;
            end if;
         end;
      end loop;
      return To_String (Result);
   end Decode;

   -------------------------------------------------------------------
   function Find_Login_Form (
      HTML                       : in     String;
      User_Field                 : in     String := "";
      Password_Field             : in     String := ""
   ) return Form_Type is
   -------------------------------------------------------------------

      Lower                      : constant String := To_Lower (HTML);
      Form                       : Form_Type;
      Last_Text                  : Unbounded_String;
      Position                   : Positive := HTML'first;
      Start                      : Natural;
      Stop                       : Natural;

      ----------------------------------------------------------------
      -- Position after the next Text, or the end of the page
      procedure Skip_Past (
         Text                    : in     String) is
      ----------------------------------------------------------------

         Where                   : constant Natural :=
                                    Index (Lower (Position .. Lower'last),
                                       Text);
      begin
         Position := (if Where = 0 then
               HTML'last + 1
            else
               Where + Text'length);
      end Skip_Past;

      ----------------------------------------------------------------
      -- end of the tag that begins at Start, a ">" in quotes isn't it
      function Tag_End return Natural is
      ----------------------------------------------------------------

         Quote                   : Character := ' ';

      begin
         for Index in Start + 1 .. HTML'last loop
            if Quote /= ' ' then
               if HTML (Index) = Quote then
                  Quote := ' ';
               end if;
            elsif HTML (Index) = '>' then
               return Index;
            elsif HTML (Index) in '"' | ''' and then
                  HTML (Index - 1) in Space_Type | '=' then
               Quote := HTML (Index);
            end if;
         end loop;
         return 0;
      end Tag_End;

      ----------------------------------------------------------------
      procedure Add_Input (
         Tag                     : in     String) is
      ----------------------------------------------------------------

         Kind                    : constant String :=
                                    To_Lower (Attribute (Tag, "type"));
         Name                    : constant String := Attribute (Tag, "name");

      begin
         if Name = "" then
            return;
         elsif Name = Password_Field or else (
               Password_Field = "" and then Kind = "password") then
            if not Form.Found then
               Form.Found := True;
               Form.Password_Field := To_Unbounded_String (Name);
               Form.User_Field := (if User_Field = "" then
                     Last_Text
                  else
                     To_Unbounded_String (User_Field));
            end if;
         elsif Kind = "hidden" then
            Form.Hidden.Append (Field (Name, Attribute (Tag, "value")));
         elsif Kind in "" | "text" | "email" | "tel" then
            Last_Text := To_Unbounded_String (Name);
         end if;
      end Add_Input;
      ----------------------------------------------------------------

   begin
      loop
         exit when Position > HTML'last;
         Start := Index (HTML (Position .. HTML'last), "<");
         exit when Start = 0;
         Position := Start;

         if Index (HTML (Start .. HTML'last), "<!--") = Start then
            Skip_Past ("-->");
         else
            Stop := Tag_End;
            exit when Stop = 0;
            Position := Stop + 1;
            declare
               Tag               : constant String :=
                                    HTML (Start + 1 .. Stop - 1);
               Name_End          : Natural := Tag'first - 1;

            begin
               while Name_End < Tag'last and then (
                     Name_End < Tag'first or else
                     Tag (Name_End + 1) not in Space_Type | '/') loop
                  Name_End := Name_End + 1;
               end loop;

               declare
                  Name           : constant String :=
                                    To_Lower (Tag (Tag'first .. Name_End));
               begin
                  if Name = "script" or else Name = "style" then
                     Skip_Past ("</" & Name);
                  elsif Name = "form" then
                     exit when Form.Found;
                     Form := (
                        Action   => To_Unbounded_String (
                                       Attribute (Tag, "action")),
                        others   => <>);
                     Last_Text := Null_Unbounded_String;
                  elsif Name = "/form" then
                     exit when Form.Found;
                     Form := (others => <>);
                     Last_Text := Null_Unbounded_String;
                  elsif Name = "input" then
                     Add_Input (Tag);
                  end if;
               end;
            end;
         end if;
      end loop;

      return (if Form.Found then Form else (others => <>));
   end Find_Login_Form;

   -------------------------------------------------------------------
   function Is_Safe (
      URL                        : in     String
   ) return Boolean is
   -------------------------------------------------------------------

      Root                       : constant String := Site (URL);
      Http                       : constant String := "http://";

   begin
      if Index (Root, "https://") = Root'first then
         return True;
      end if;

      declare
         Host                    : constant String :=
                                    Root (Root'first + Http'length ..
                                       Root'last);
         Colon                   : constant Natural := Index (Host, ":");
         Name                    : constant String :=
                                    (if Colon = 0 then
                                       Host
                                    else
                                       Host (Host'first .. Colon - 1));
      begin
         -- "localhost:x@example.com" is example.com
         return Index (Host, "@") = 0 and then
            Name in "localhost" | "127.0.0.1";
      end;
   end Is_Safe;

   -------------------------------------------------------------------
   function Site (
      URL                        : in     String
   ) return String is
   -------------------------------------------------------------------

      Lower                      : constant String := To_Lower (URL);
      First                      : Natural := 0;
      Last                       : Natural;

   begin
      if Index (Lower, "http://") = Lower'first then
         First := Lower'first + 7;
      elsif Index (Lower, "https://") = Lower'first then
         First := Lower'first + 8;
      end if;

      if First /= 0 then
         Last := First - 1;
         while Last < Lower'last and then
               Lower (Last + 1) not in '/' | '?' | '#' | '\' loop
            Last := Last + 1;
         end loop;
         if Last >= First then
            return Lower (Lower'first .. Last);
         end if;
      end if;
      raise Web_Error with "not a web address: """ & URL & """";
   end Site;

   -------------------------------------------------------------------
   function Without_Query (
      URL                        : in     String
   ) return String is
   -------------------------------------------------------------------

   begin
      for Index in URL'range loop
         if URL (Index) in '?' | '#' then
            return URL (URL'first .. Index - 1);
         end if;
      end loop;
      return URL;
   end Without_Query;

end Ada_Lib.Web.Page;
