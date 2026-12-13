with Ada_Lib.Sheet.JSON;
with Ada_Lib.Sheet.Lookup;
with AUnit.Assertions; use AUnit.Assertions;
with AUnit.Simple_Test_Cases;

package body Ada_Lib.Sheet.Tests is

   ---------------------------------------------------------------
   procedure Column_Conversion (
      Test                       : in out AUnit.Test_Cases.Test_Case'class) is
   pragma Unreferenced (Test);
   ---------------------------------------------------------------

      ------------------------------------------------------------
      procedure Expect_Error (
         Letters                 : in     String) is
      ------------------------------------------------------------

      begin
         declare
            Column               : constant Column_Type := To_Column (Letters);
         begin
            Assert (False, """" & Letters & """ gave column" & Column'img);
         end;
      exception
         when Sheet_Error =>
            Null;
      end Expect_Error;
      ------------------------------------------------------------

   begin
      Assert (To_Column ("A") = 1, "A");
      Assert (To_Column (" z ") = 26, "z with spaces");
      Assert (To_Column ("aa") = 27, "aa");
      Assert (To_Letters (Column_Type'last) = "ZZZ", "last column");
      for Column in Column_Type loop
         Assert (To_Column (To_Letters (Column)) = Column,
            "column" & Column'img);
      end loop;
      Expect_Error ("");
      Expect_Error ("3");
      Expect_Error ("AAAA");
   end Column_Conversion;

   ---------------------------------------------------------------
   procedure JSON_Text (
      Test                       : in out AUnit.Test_Cases.Test_Case'class) is
   pragma Unreferenced (Test);
   ---------------------------------------------------------------

      Text                       : constant String :=
                                    "a ""quote"" \ tab" & ASCII.HT & "end";
      Doc                        : constant JSON.Document := JSON.Parse (
                                    "{""values"":[[" & JSON.Quote (Text) &
                                    ",true,12.5]]}");
      Row                        : constant JSON.Node := Doc.Element (
                                    Doc.Member (Doc.Root, "values"), 1);
   begin
      Assert (Doc.Length (Row) = 3, "number of cells");
      Assert (Doc.Text (Doc.Element (Row, 1)) = Text, "quoted text");
      Assert (Doc.Text (Doc.Element (Row, 2)) = "true", "boolean");
      Assert (Doc.Text (Doc.Element (Row, 3)) = "12.5", "number");
   end JSON_Text;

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
   procedure Open_Failures (
      Test                       : in out AUnit.Test_Cases.Test_Case'class) is
   pragma Unreferenced (Test);
   ---------------------------------------------------------------

      Handle                     : Handle_Type;
      Table                      : Ada_Lib.Sheet.Lookup.Table_Type;

   begin
      begin
         Handle.Open ("http://example.com/not a sheet");
         Assert (False, "a bad URL was opened");
      exception
         when Sheet_Error =>
            Assert (not Handle.Is_Open, "handle open after bad URL");
      end;

      begin
         Handle.Open ("sheet_id", Credentials_File => "/no/such/file");
         Assert (False, "opened without a key file");
      exception
         when Sheet_Error =>
            Assert (not Handle.Is_Open, "handle open without a key file");
      end;

      begin
         Table.Open ("sheet_id", Name_Column => "B", Value_Column => 2);
         Assert (False, "opened with names and values in the same column");
      exception
         when Sheet_Error =>
            Assert (not Table.Is_Open, "table open with bad columns");
      end;

      begin
         Handle.Write (1, "A", "value");
         Assert (False, "wrote to a closed handle");
      exception
         when Sheet_Error =>
            Null;
      end;
   end Open_Failures;

   ---------------------------------------------------------------
   overriding
   procedure Register_Tests (
      Test                       : in out Test_Type) is
   ---------------------------------------------------------------

   begin
      Test.Add_Routine (AUnit.Test_Cases.Routine_Spec'(
         Routine        => Column_Conversion'access,
         Routine_Name   => AUnit.Format ("Column_Conversion")));

      Test.Add_Routine (AUnit.Test_Cases.Routine_Spec'(
         Routine        => JSON_Text'access,
         Routine_Name   => AUnit.Format ("JSON_Text")));

      Test.Add_Routine (AUnit.Test_Cases.Routine_Spec'(
         Routine        => Open_Failures'access,
         Routine_Name   => AUnit.Format ("Open_Failures")));

      Test.Add_Routine (AUnit.Test_Cases.Routine_Spec'(
         Routine        => Slice_Values'access,
         Routine_Name   => AUnit.Format ("Slice_Values")));
   end Register_Tests;

   ---------------------------------------------------------------
   procedure Slice_Values (
      Test                       : in out AUnit.Test_Cases.Test_Case'class) is
   pragma Unreferenced (Test);
   ---------------------------------------------------------------

      Grid                       : Grid_Type;
      Values                     : constant Value_Array := (
                                    To_Unbounded_String ("name"),
                                    To_Unbounded_String ("one"),
                                    Null_Unbounded_String,
                                    To_Unbounded_String ("three"),
                                    Null_Unbounded_String);
   begin
      Grid.Rows.Append (To_Update (1, 1, Values).Values);
      Assert (Row_Count (Grid) = 1, "number of rows");
      Assert (Column_Count (Grid, 1) = 5, "number of columns");
      Assert (Column_Count (Grid, 2) = 0, "columns after the last row");
      Assert (Slice (Grid, 1, 2, 0) = Values (2 .. 4),
         "empty cells at the end are left off");
      Assert (Slice (Grid, 1, 4, 3)'length = 3, "asked for 3 values");
      Assert (Slice (Grid, 1, 9, 0)'length = 0, "after the last column");
      Assert (Slice (Grid, 2, 1, 0)'length = 0, "after the last row");
      Assert (Cell (Grid, 2, 1) = "", "cell after the last row");
   end Slice_Values;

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

end Ada_Lib.Sheet.Tests;
