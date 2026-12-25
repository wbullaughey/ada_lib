with Ada.Directories;

package Ada_Lib.Directory is

   IO_Failed                     : exception;
   Bad_Path                      : exception;
   Failed                        : exception;

   type Allow_Type is array (Ada.Directories.File_Kind) of Boolean;

   Default_Allow                 : constant Allow_Type := (
      Ada.Directories.Ordinary_File => True,
      others                        => False);

   Allow_Directories             : constant Allow_Type := (
      Ada.Directories.Directory  => True,
      others                     => False);

   -- a directory is deleted with everything in it.
   -- raises Failed if Name can't be deleted, unless Ignore_Errors is set. Set
   -- it to clean up in an exception handler or Finalize
   procedure Delete (
      Name                       : in     String;
      Allow                      : in     Allow_Type := Default_Allow;
      Must_Exist                 : in     Boolean := False;
      Ignore_Errors              : in     Boolean := False);

   function Exists (
      Name                       : in     String
   ) return Boolean
   with pre => Name'length > 0;

   function Full_Name (
      Name                       : in     String
   ) return String
   with pre => Name'length > 0;

   function Kind (
      Name                       : in     String
   ) return Ada.Directories.File_Kind
   with pre => Name'length > 0;

   function Is_Executable (
      File_Name                  : String
   ) return Boolean;

   -- makes a new temporary directory that only this user can read, and
   -- returns its name. The caller has to delete it.
   -- raises IO_Failed if it can't be made
   function Make_Private_Directory
   return String;

   -- returns all of the file, which is not changed and can be binary.
   -- raises IO_Failed if it can't be read
   function Read_File (
      Name                       : in     String
   ) return String;

   -- makes a file that has just Content, replacing one that is there.
   -- raises IO_Failed if it can't be written
   procedure Write_File (
      Name                       : in     String;
      Content                    : in     String);

end Ada_Lib.Directory;
