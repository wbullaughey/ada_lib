--  Read and write Google Sheets through the Sheets API (v4).
--
--     Handle   : Ada_Lib.Sheet.Handle_Type;
--     ...
--     Handle.Open ("https://docs.google.com/spreadsheets/d/...", "Schedule");
--     Put_Line (Read (Handle, Row => 2, Column => "B"));
--     Write (Handle, Row => 2, Column => "E", Value => "sent");
--
--  A handle is one tab of one spreadsheet. It closes itself when it goes
--  out of scope. Writes go straight to Google, there is no save step.
--
--  To use several tabs of a spreadsheet open it once and then each tab, so
--  they share signing in to Google and the list of tabs:
--
--     Book     : constant Spreadsheet_Type := Open (URL);
--     Jobs     : constant Handle_Type := Open (Book, "Jobs");
--     People   : constant Handle_Type := Open (Book, "People");
--
--  Access uses a Google Cloud service account. Its JSON key file is named
--  by the Credentials_File parameter of Open, or else by the environment
--  variable GOOGLE_APPLICATION_CREDENTIALS. The spreadsheet must be shared
--  with the service account's email address, as Viewer to read or Editor
--  to write.
--
--  Needs curl and openssl on PATH. Use a handle from one task at a time.
--
--  Every Read and Write is a request to Google, which allows about 60 reads
--  and 60 writes a minute for a service account, shared by all programs
--  using it. A request counts once however many cells it has, so use
--  Read_All or Read_Array rather than reading many cells one at a time.
--  When there have been too many, the call waits and tries again. See
--  Maximum_Quota_Wait.

with Ada.Strings.Unbounded;
private with Ada.Containers.Vectors;
private with Ada.Finalization;

package Ada_Lib.Sheet is

   Sheet_Error                   : exception;

   subtype Row_Type              is Positive;
   subtype Column_Type           is Positive range 1 .. 18_278;   -- A .. ZZZ

   -- Formatted   the text shown in the sheet, "9/20/2026"
   -- Unformatted the value behind it. dates are day numbers, "46285",
   --             counted from 1899-12-30
   -- Formula     the text of the formula for cells that have one
   type Format_Type              is (Formatted, Unformatted, Formula);

   -- As_Typed    as if typed into the sheet. "12" becomes a number,
   --             "9/20/2026" a date and "=A1*2" a formula
   -- Literal     stored as text exactly as given. use it for text from
   --             outside the program and for values such as "+14845551212"
   type Input_Type               is (As_Typed, Literal);

   -- values from neighboring columns of a row, left to right
   type Value_Array              is array (Positive range <>) of
                                    Ada.Strings.Unbounded.Unbounded_String;

   type Handle_Type              is tagged limited private;

   -- a whole spreadsheet, for opening its tabs
   type Spreadsheet_Type         is tagged limited private;

   -- a copy of all the cells of a tab, see Read_All
   type Grid_Type                is private;

   -- see the procedure Open for URL and Credentials_File. Only the key file
   -- is read, requests are not made to Google until a tab is opened.
   -- raises Sheet_Error if the URL or the key file is bad
   function Open (
      URL                        : in     String;
      Credentials_File           : in     String := ""
   ) return Spreadsheet_Type;

   -- opens a tab. If Tab is empty the tab the URL points at is opened, see
   -- the procedure Open. The list of tabs is read the first time a tab is
   -- opened, open the spreadsheet again to see tabs added later.
   -- The handle can be used after Spreadsheet goes out of scope.
   -- raises Sheet_Error if the tab can't be opened
   function Open (
      Spreadsheet                : in     Spreadsheet_Type'class;
      Tab                        : in     String := ""
   ) return Handle_Type;

   -- the ID Google gives the spreadsheet, the part of its URL after "/d/"
   function Spreadsheet_Id (
      Spreadsheet                : in     Spreadsheet_Type
   ) return String;

   -- URL is the address shown by the browser, or just the spreadsheet's ID.
   -- If Tab is empty the tab the URL points at (its "gid=") is opened, or
   -- the first tab if it doesn't have one.
   -- A handle that is already open is closed first.
   -- raises Sheet_Error if the sheet can't be opened
   procedure Open (
      Handle                     : in out Handle_Type;
      URL                        : in     String;
      Tab                        : in     String := "";
      Credentials_File           : in     String := "");

   procedure Close (
      Handle                     : in out Handle_Type);

   function Is_Open (
      Handle                     : in     Handle_Type
   ) return Boolean;

   -- name of the tab that was opened
   function Tab_Name (
      Handle                     : in     Handle_Type
   ) return String;

   -- returns "" for an empty cell, "TRUE" or "FALSE" for a checkbox
   function Read (
      Handle                     : in     Handle_Type;
      Row                        : in     Row_Type;
      Column                     : in     Column_Type;
      Format                     : in     Format_Type := Formatted
   ) return String;

   -- Column is letters, "C"
   function Read (
      Handle                     : in     Handle_Type;
      Row                        : in     Row_Type;
      Column                     : in     String;
      Format                     : in     Format_Type := Formatted
   ) return String;

   -- an empty Value clears the cell
   procedure Write (
      Handle                     : in     Handle_Type;
      Row                        : in     Row_Type;
      Column                     : in     Column_Type;
      Value                      : in     String;
      Input                      : in     Input_Type := As_Typed);

   procedure Write (
      Handle                     : in     Handle_Type;
      Row                        : in     Row_Type;
      Column                     : in     String;
      Value                      : in     String;
      Input                      : in     Input_Type := As_Typed);

   -- reads neighboring cells of Row beginning at First_Column.
   -- Count = 0 reads up to the last cell of the row that has a value,
   -- otherwise exactly Count values are returned, "" for empty cells
   function Read_Array (
      Handle                     : in     Handle_Type;
      Row                        : in     Row_Type;
      First_Column               : in     Column_Type;
      Count                      : in     Natural := 0;
      Format                     : in     Format_Type := Formatted
   ) return Value_Array;

   -- reads all of the tab in one request. Use Cell, Row_Count,
   -- Column_Count and Slice to get values from the result, they don't make
   -- requests. Changes made to the sheet later are not seen in the result
   function Read_All (
      Handle                     : in     Handle_Type;
      Format                     : in     Format_Type := Formatted
   ) return Grid_Type;

   -- rows up to the last one with a value
   function Row_Count (
      Grid                       : in     Grid_Type
   ) return Natural;

   -- columns of Row up to the last one with a value, 0 for an empty row
   function Column_Count (
      Grid                       : in     Grid_Type;
      Row                        : in     Row_Type
   ) return Natural;

   -- returns "" for an empty cell and for one after the last row or column
   function Cell (
      Grid                       : in     Grid_Type;
      Row                        : in     Row_Type;
      Column                     : in     Column_Type
   ) return String;

   -- neighboring cells of Row beginning at First_Column. see Read_Array
   -- for Count
   function Slice (
      Grid                       : in     Grid_Type;
      Row                        : in     Row_Type;
      First_Column               : in     Column_Type;
      Count                      : in     Natural := 0
   ) return Value_Array;

   -- writes neighboring cells of Row beginning at First_Column, in one
   -- request. Cells after the last value are not changed. To shorten an
   -- array pad Values with empty strings, they clear the cells
   procedure Write_Array (
      Handle                     : in     Handle_Type;
      Row                        : in     Row_Type;
      First_Column               : in     Column_Type;
      Values                     : in     Value_Array;
      Input                      : in     Input_Type := As_Typed);

   -- removes Count rows from the tab, beginning at Row, so that every row
   -- below them moves up. The rows of a Grid_Type read earlier, and any row
   -- number taken from one, are stale afterwards. Deleting several rows one
   -- call at a time therefore goes from the bottom up, so that the rows still
   -- to go keep the numbers they were found at.
   procedure Delete_Rows (
      Handle                     : in     Handle_Type;
      Row                        : in     Row_Type;
      Count                      : in     Positive := 1);

   -- removes Count columns from the tab, beginning at Column, so that every
   -- column to their right moves left. A Grid_Type read earlier, and any
   -- column number taken from one, are stale afterwards. A formula in a
   -- neighbouring column that refers to a deleted cell is left broken, so
   -- write any value it holds before deleting.
   procedure Delete_Columns (
      Handle                     : in     Handle_Type;
      Column                     : in     Column_Type;
      Count                      : in     Positive := 1);

   -- adds Count empty columns to the tab at Column, so that the column that
   -- was there and every one to its right move right. They take their width
   -- and formatting from the column to their left, as "insert column right"
   -- does in the sheet itself, but not its data validation: a checkbox
   -- column is inherited as an empty one that looks the same, so call
   -- Set_Checkboxes to give the new column its ticks. Their cells are empty,
   -- and a Grid_Type read earlier is stale afterwards.
   procedure Insert_Columns (
      Handle                     : in     Handle_Type;
      Column                     : in     Column_Type;
      Count                      : in     Positive := 1);

   -- gives every cell of Column from First_Row to Last_Row a checkbox: the
   -- TRUE/FALSE tick a schedule is filled in with. Inserting a column copies
   -- the look of its neighbour but not its data validation, and a column
   -- without the validation shows TRUE and FALSE as words, so a column added
   -- to a schedule is given it here rather than copied from a neighbour that
   -- may have been added the same way and have none either.
   procedure Set_Checkboxes (
      Handle                     : in     Handle_Type;
      Column                     : in     Column_Type;
      First_Row                  : in     Row_Type;
      Last_Row                   : in     Row_Type);

   -- "C" => 3, "aa" => 27. raises Sheet_Error if not a column's letters
   function To_Column (
      Letters                    : in     String
   ) return Column_Type;

   -- 3 => "C", 27 => "AA"
   function To_Letters (
      Column                     : in     Column_Type
   ) return String;

   -- the longest, in seconds, that a call waits for Google to accept more
   -- requests after too many in a minute. When it is used up Sheet_Error is
   -- raised. Set it to 0.0 to not wait.
   Maximum_Quota_Wait            : Duration := 100.0;

   Debug                         : Boolean := False;

private

   use Ada.Strings.Unbounded;

   -- shared by a spreadsheet and the handles of its tabs
   type State_Type;
   type State_Access             is access State_Type;

   type Handle_Type              is new Ada.Finalization.Limited_Controlled
                                    with record
      State                      : State_Access := Null;
      Tab                        : Unbounded_String;
   end record;

   overriding
   procedure Finalize (
      Handle                     : in out Handle_Type);

   type Spreadsheet_Type         is new Ada.Finalization.Limited_Controlled
                                    with record
      State                      : State_Access := Null;
   end record;

   overriding
   procedure Finalize (
      Spreadsheet                : in out Spreadsheet_Type);

   -- cells read by a single request. empty cells at the end of a row and
   -- empty rows at the end are not included
   package Cell_Package          is new Ada.Containers.Vectors (
      Positive, Unbounded_String);
   package Row_Package           is new Ada.Containers.Vectors (
      Positive, Cell_Package.Vector, Cell_Package."=");

   type Grid_Type                is record
      Rows                       : Row_Package.Vector;
   end record;

   type Update_Type              is record
      Row                        : Row_Type;
      First_Column               : Column_Type;
      Values                     : Cell_Package.Vector;
   end record;

   type Update_Array             is array (Positive range <>) of Update_Type;

   function To_Update (
      Row                        : in     Row_Type;
      First_Column               : in     Column_Type;
      Values                     : in     Value_Array
   ) return Update_Type;

   -- makes all of the updates in one request, all or none are made
   procedure Write_Updates (
      Handle                     : in     Handle_Type'class;
      Updates                    : in     Update_Array;
      Input                      : in     Input_Type);

end Ada_Lib.Sheet;
