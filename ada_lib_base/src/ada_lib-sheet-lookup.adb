with Ada.Characters.Handling;
with Ada.Strings.Fixed;
with Ada_Lib.Trace; use Ada_Lib.Trace;

package body Ada_Lib.Sheet.Lookup is

   Not_Found                     : constant := 0;

   -- returns Not_Found if no row has the name
   function Find_Row (
      Table                      : in     Table_Type;
      Grid                       : in     Grid_Type;
      Name                       : in     String
   ) return Natural;

   function Normalize (
      Name                       : in     String
   ) return String is (
      Ada.Characters.Handling.To_Upper (
         Ada.Strings.Fixed.Trim (Name, Ada.Strings.Both)));

   -- raises Name_Not_Found if no row has the name
   function Require_Row (
      Table                      : in     Table_Type;
      Grid                       : in     Grid_Type;
      Name                       : in     String
   ) return Row_Type;

   function Start_Column (
      Table                      : in     Table_Type;
      First_Column               : in     Optional_Column_Type
   ) return Column_Type is (
      (if First_Column = Opened_Column then
         Table.Value_Column
      else
         First_Column));

   -------------------------------------------------------------------
   procedure Close (
      Table                      : in out Table_Type) is
   -------------------------------------------------------------------

   begin
      Table.Handle.Close;
   end Close;

   -------------------------------------------------------------------
   function Find_Row (
      Table                      : in     Table_Type;
      Grid                       : in     Grid_Type;
      Name                       : in     String
   ) return Natural is
   -------------------------------------------------------------------

      Key                        : constant String := Normalize (Name);

   begin
      if Key = "" then
         raise Sheet_Error with "the name to look up is empty";
      end if;

      for Row in Table.First_Row .. Row_Count (Grid) loop
         if Normalize (Cell (Grid, Row, Table.Name_Column)) = Key then
            Log_Here (Debug, "name " & Name & " row" & Row'img);
            return Row;
         end if;
      end loop;

      return Not_Found;
   end Find_Row;

   -------------------------------------------------------------------
   function Has_Name (
      Table                      : in     Table_Type;
      Name                       : in     String
   ) return Boolean is
   -------------------------------------------------------------------

   begin
      return Find_Row (Table, Table.Handle.Read_All, Name) /=
         Not_Found;
   end Has_Name;

   -------------------------------------------------------------------
   function Is_Open (
      Table                      : in     Table_Type
   ) return Boolean is
   -------------------------------------------------------------------

   begin
      return Table.Handle.Is_Open;
   end Is_Open;

   -------------------------------------------------------------------
   procedure Open (
      Table                      : in out Table_Type;
      URL                        : in     String;
      Name_Column                : in     String;
      Value_Column               : in     Column_Type;
      Tab                        : in     String := "";
      First_Row                  : in     Row_Type := 1;
      Credentials_File           : in     String := "") is
   -------------------------------------------------------------------

      Name_Number                : constant Column_Type :=
                                    To_Column (Name_Column);

   begin
      if Name_Number = Value_Column then
         raise Sheet_Error with
            "the names and values can't both be in column " &
            To_Letters (Value_Column);
      end if;

      Table.Handle.Open (URL, Tab, Credentials_File);
      Table.First_Row := First_Row;
      Table.Name_Column := Name_Number;
      Table.Value_Column := Value_Column;
   end Open;

   -------------------------------------------------------------------
   function Read (
      Table                      : in     Table_Type;
      Name                       : in     String;
      Format                     : in     Format_Type := Formatted
   ) return String is
   -------------------------------------------------------------------

      Values                     : constant Value_Array :=
                                    Table.Read_Array (Name,
                                       Count    => 1,
                                       Format   => Format);
   begin
      return To_String (Values (Values'first));
   end Read;

   -------------------------------------------------------------------
   function Read_Array (
      Table                      : in     Table_Type;
      Name                       : in     String;
      First_Column               : in     Optional_Column_Type :=
                                             Opened_Column;
      Count                      : in     Natural := 0;
      Format                     : in     Format_Type := Formatted
   ) return Value_Array is
   -------------------------------------------------------------------

      -- names are always compared as they are shown in the sheet
      Grid                       : constant Grid_Type :=
                                    Table.Handle.Read_All;
      Row                        : constant Row_Type :=
                                    Require_Row (Table, Grid, Name);
      Column                     : constant Column_Type :=
                                    Start_Column (Table, First_Column);
   begin
      return (if Format = Formatted then
            Slice (Grid, Row, Column, Count)
         else
            Table.Handle.Read_Array (Row, Column, Count, Format));
   end Read_Array;

   -------------------------------------------------------------------
   function Require_Row (
      Table                      : in     Table_Type;
      Grid                       : in     Grid_Type;
      Name                       : in     String
   ) return Row_Type is
   -------------------------------------------------------------------

      Row                        : constant Natural :=
                                    Find_Row (Table, Grid, Name);
   begin
      if Row = Not_Found then
         raise Name_Not_Found with "no row named """ & Name &
            """ in tab """ & Table.Handle.Tab_Name & """";
      end if;
      return Row;
   end Require_Row;

   -------------------------------------------------------------------
   procedure Write (
      Table                      : in     Table_Type;
      Name                       : in     String;
      Value                      : in     String;
      Add                        : in     Boolean := True;
      Input                      : in     Input_Type := As_Typed) is
   -------------------------------------------------------------------

   begin
      Table.Write_Array (Name, (1 => To_Unbounded_String (Value)),
         Add      => Add,
         Input    => Input);
   end Write;

   -------------------------------------------------------------------
   procedure Write_Array (
      Table                      : in     Table_Type;
      Name                       : in     String;
      Values                     : in     Value_Array;
      First_Column               : in     Optional_Column_Type :=
                                             Opened_Column;
      Add                        : in     Boolean := True;
      Input                      : in     Input_Type := As_Typed) is
   -------------------------------------------------------------------

      Column                     : constant Column_Type :=
                                    Start_Column (Table, First_Column);
      Grid                       : constant Grid_Type :=
                                    Table.Handle.Read_All;
      Row                        : Natural :=
                                    (if Add then
                                       Find_Row (Table, Grid, Name)
                                    else
                                       Require_Row (Table, Grid, Name));

      ----------------------------------------------------------------
      function In_Use (
         Candidate               : in     Row_Type
      ) return Boolean is
      ----------------------------------------------------------------

      begin
         return Cell (Grid, Candidate, Table.Name_Column) /= "" or else (
            for some Offset in 0 .. Values'length - 1 =>
               Cell (Grid, Candidate, Column + Offset) /= "");
      end In_Use;
      ----------------------------------------------------------------

   begin
      if Table.Name_Column in Column .. Column + Values'length - 1 then
         raise Sheet_Error with "the values would replace the name in column "
            & To_Letters (Table.Name_Column);
      end if;

      if Row /= Not_Found then
         Table.Handle.Write_Array (Row, Column, Values, Input);
         return;
      end if;

      -- add it after the last row with anything in the cells to be written
      Row := Integer'max (Table.First_Row, Row_Count (Grid) + 1);
      while Row > Table.First_Row and then not In_Use (Row - 1) loop
         Row := Row - 1;
      end loop;
      Log_Here (Debug, "add " & Name & " at row" & Row'img);

      -- the name is kept as text, "1/2" must not become a date. a leading
      -- apostrophe does that for input treated as typed
      Write_Updates (Table.Handle, (
            To_Update (Row, Table.Name_Column, (
               1 => To_Unbounded_String (
                  (if Input = As_Typed then "'" else "") & Name))),
            To_Update (Row, Column, Values)),
         Input);
   end Write_Array;

end Ada_Lib.Sheet.Lookup;
