--  Treat a sheet as a lookup table. Each row has a name in one column and
--  its value in another, or an array of values in neighboring columns.
--
--     Table    : Ada_Lib.Sheet.Lookup.Table_Type;
--     ...
--     Table.Open (URL, Tab => "Job 1", Name_Column => "A", Value_Column => 2);
--     Put_Line (Read (Table, "Description"));
--     Write (Table, "Date", "Sunday");
--
--  Names are compared ignoring case and spaces at either end. If a name is
--  in more than one row the first one is used.
--
--  The sheet is read again by each call so changes made by others are seen.
--  Don't sort or insert rows while a program is writing, the row can move
--  between finding the name and writing the value.

package Ada_Lib.Sheet.Lookup is

   Name_Not_Found                : exception;

   -- use the Value_Column given to Open
   Opened_Column                 : constant := 0;

   subtype Optional_Column_Type  is Natural range Opened_Column ..
                                    Column_Type'last;

   type Table_Type               is tagged limited private;

   -- see Ada_Lib.Sheet.Open for URL, Tab and Credentials_File.
   -- Name_Column is the letters of the column with the names.
   -- Value_Column is the number of the column with the value, 2 for B. It
   -- is the first column for an array.
   -- First_Row is the first row of the table. Use 2 if row 1 has headings,
   -- so a heading can't be taken for a name.
   procedure Open (
      Table                      : in out Table_Type;
      URL                        : in     String;
      Name_Column                : in     String;
      Value_Column               : in     Column_Type;
      Tab                        : in     String := "";
      First_Row                  : in     Row_Type := 1;
      Credentials_File           : in     String := "");

   procedure Close (
      Table                      : in out Table_Type);

   function Is_Open (
      Table                      : in     Table_Type
   ) return Boolean;

   function Has_Name (
      Table                      : in     Table_Type;
      Name                       : in     String
   ) return Boolean;

   -- returns "" if the name has no value
   -- raises Name_Not_Found if no row has the name
   function Read (
      Table                      : in     Table_Type;
      Name                       : in     String;
      Format                     : in     Format_Type := Formatted
   ) return String;

   -- if no row has the name a row is added after the end of the table
   -- when Add is set, otherwise Name_Not_Found is raised
   procedure Write (
      Table                      : in     Table_Type;
      Name                       : in     String;
      Value                      : in     String;
      Add                        : in     Boolean := True;
      Input                      : in     Input_Type := As_Typed);

   -- the array begins at First_Column. see Ada_Lib.Sheet.Read_Array for Count
   -- raises Name_Not_Found if no row has the name
   function Read_Array (
      Table                      : in     Table_Type;
      Name                       : in     String;
      First_Column               : in     Optional_Column_Type :=
                                             Opened_Column;
      Count                      : in     Natural := 0;
      Format                     : in     Format_Type := Formatted
   ) return Value_Array;

   -- the array begins at First_Column. Cells after the last value are not
   -- changed, see Ada_Lib.Sheet.Write_Array. see Write for Add
   procedure Write_Array (
      Table                      : in     Table_Type;
      Name                       : in     String;
      Values                     : in     Value_Array;
      First_Column               : in     Optional_Column_Type :=
                                             Opened_Column;
      Add                        : in     Boolean := True;
      Input                      : in     Input_Type := As_Typed);

private

   type Table_Type               is tagged limited record
      Handle                     : Handle_Type;
      First_Row                  : Row_Type := 1;
      Name_Column                : Column_Type := 1;
      Value_Column               : Column_Type := 2;
   end record;

end Ada_Lib.Sheet.Lookup;
