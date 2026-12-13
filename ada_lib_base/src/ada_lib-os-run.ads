with Ada.Text_IO;
with GNAT.OS_Lib;

package Ada_Lib.OS.Run is

   Failed                        : exception;

   procedure Kill_All (
      Name                       : in     String);

   procedure Kill_Remote (
      Process_ID                 : in     GNAT.OS_Lib.Process_Id;
      Tree                       : in     Boolean := False);

   function Non_Blocking_Spawn (                   -- run on remote host
      Remote                     : in     String;
      Program                    : in     String;
      User                       : in     String;
      Parameters                 : in     String;
      Process_ID                 : access GNAT.OS_Lib.Process_Id := Null;
      Output_File                : in     String := ""
   ) return Boolean;

   function Non_Blocking_Spawn (                   -- run local
      Program                    : in     String;
      Parameters                 : in     String;
      Process_ID                 : access GNAT.OS_Lib.Process_Id := Null;
      Output_File                : in     String := ""
   ) return Boolean;

   function Spawn (                                -- run on remote host
      Remote                     : in     String;
      Program                    : in     String;
      User                       : in     String;
      Parameters                 : in     String;
      Output_File                : in     String := "";
      Zero_Ok                    : in     Boolean := False
   ) return OS_Exit_Code_Type;

   -- returns 1st line from output file. raises exception for failure
   function Spawn (
      Program                    : in     String;
      Parameters                 : in     String;
      Zero_Ok                    : in     Boolean := False
   ) return String;

   -- returns 0 on success, optionally output written to output file
   function Spawn (                                -- run local
      Program                    : in     String;
      Parameters                 : in     String;
      Output_File                : in     String := "";
      Zero_Ok                    : in     Boolean := False
   ) return OS_Exit_Code_Type;

   -- run local with Input on its standard input. returns all of its output,
   -- which is not changed and can be binary. Merge_Errors includes standard
   -- error. No temporary files are used, so Input can be a password.
   -- Program is found on PATH unless it has a directory. Each of Arguments is
   -- passed as it is, spaces and quotes have no meaning.
   -- raises Failed if Program isn't found, not if Exit_Code isn't 0
   -- All of Input is sent before output is read. Don't send a lot to a
   -- program that writes a lot before it has read it all, both would wait
   function Spawn (
      Program                    : in     String;
      Arguments                  : in     GNAT.OS_Lib.Argument_List;
      Input                      : in     String;
      Exit_Code                  :    out Integer;
      Merge_Errors               : in     Boolean := True
   ) return String;

   generic
      type Context_Type is tagged private;   -- used to pass data to caller

   package Spawn_Package is
   -- calls a callback procedure to handle data from output file

      -- callback passed open file descripter
      type File_Callback_Access is access procedure (
         Context                 : in out Context_Type;
         File                    : in out Ada.Text_IO.File_Type);

      -- callback called for each line of output file
      type Line_Callback_Access is access procedure (
         Context                 : in out Context_Type;
         Line                    : in     String);

      procedure Spawn (
         Program                 : in     String;
         Parameters              : in     String;
         Context                 : in out Context_Type;
         Callback                : in     File_Callback_Access;
         Zero_Ok                 : in     Boolean := False);

      procedure Spawn (
         Program                 : in     String;
         Parameters              : in     String;
         Context                 : in out Context_Type;
         Callback                : in     Line_Callback_Access;
         Zero_Ok                 : in     Boolean := False);

   end Spawn_Package;

   procedure Wait_For_Remote (
      Process_ID                 :     out GNAT.OS_Lib.Process_Id);

end Ada_Lib.OS.Run;
