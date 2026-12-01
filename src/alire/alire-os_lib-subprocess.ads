with AAA.Strings;

with GNAT.OS_Lib;

package Alire.OS_Lib.Subprocess is

   --  Separate from Alire.OS_Lib because not preelaborable

   subtype Env_Map is AAA.Strings.Map;
   --  Variable name -> value. Every spawning subprogram below that takes an
   --  Env makes these variables visible to the child process, on top of the
   --  environment of alr itself (as seen by the child, they override it). The
   --  executable is also looked up in the PATH that results from Env. The
   --  environment of alr is the same before and after the call.

   No_Env : constant Env_Map := AAA.Strings.Empty_Map;

   function Locate_In_Path (Name : String;
                            Env  : Env_Map := No_Env) return String;
   --  Returns full path to Name command or "" if not found

   function Split_Arguments (Arguments : String) return AAA.Strings.Vector;
   --  Splits a string into arguments using shell-style quoting rules
   --  (space/tab-separated words, double quotes to group space-separated
   --  words, backslash `\` to escape quotes, and single quotes to group
   --  without escaping between the quotes)

   procedure Checked_Spawn
     (Command             : String;
      Arguments           : AAA.Strings.Vector;
      Understands_Verbose : Boolean := False;
      Dim_Output          : Boolean := True;
      Run_Privileged      : Boolean := False;
      Env                 : Env_Map := No_Env);
   --  Either succeeds or raises Checked_Error with the code and output as
   --  info. When Run_Privileged is True and the process is not already running
   --  as superuser, the command is automatically prefixed with sudo.

   type Code_Array is array (Positive range <>) of Integer;
   --  An array of exit codes that won't cause the following calls to raise

   function Checked_Spawn_And_Capture
     (Command             : String;
      Arguments           : AAA.Strings.Vector;
      Understands_Verbose : Boolean := False;
      Err_To_Out          : Boolean := False;
      Valid_Exit_Codes    : Code_Array := (1 => 0);
      Env                 : Env_Map := No_Env) return AAA.Strings.Vector;
   --  Either succeeds or raises Checked_Error with the code and output as
   --  info. Output is captured and returned on success. The exit code is
   --  checked against the Valid_Exit_Codes.

   function Unchecked_Spawn_And_Capture
     (Command             : String;
      Arguments           : AAA.Strings.Vector;
      Output              : in out AAA.Strings.Vector;
      Understands_Verbose : Boolean := False;
      Err_To_Out          : Boolean := False;
      Env                 : Env_Map := No_Env) return Integer;
   --  Returns the output and exit code of the spawned command

   function Unchecked_Spawn
     (Command             : String;
      Arguments           : AAA.Strings.Vector;
      Understands_Verbose : Boolean := False;
      Dim_Output          : Boolean := True;
      Env                 : Env_Map := No_Env) return Integer;
   --  Doesn't capture output but doesn't fail on error either

   Child_Failed : exception;
   --  Used to notify that a subprocess launched by Spawn_Raw completed with
   --  non-zero error

   procedure Spawn_Raw
     (Command             : String;
      Arguments           : AAA.Strings.Vector;
      Env                 : Env_Map := No_Env);
   --  Direct launch, without any shenanigangs on output, for example for
   --  respawning the canonical version.
   --  Raises CHILD_FAILED if exit code /= 0.

   function Non_Blocking_Spawn
     (Program     : Any_Path;
      Args        : GNAT.OS_Lib.Argument_List;
      Output_File : String;
      Err_To_Out  : Boolean := False;
      Env         : Env_Map := No_Env) return GNAT.OS_Lib.Process_Id;
   --  As GNAT.OS_Lib.Non_Blocking_Spawn, with output redirected to a file.
   --  Program must be a full path, it is not searched for in the PATH.

end Alire.OS_Lib.Subprocess;
