with AAA.Strings;

with Den.Walk;

with Alire.Directories;
with Alire.OS_Lib.Subprocess;
with Alire.Utils.Text_Files;

package body Alire.Roots.Probes is

   use Directories.Operators;

   Probe_Unit : constant String := "alire_toolchain_probe";
   --  Name of the empty unit, and of the folder that holds its spec

   Probe_Spec : constant Simple_File := Probe_Unit & ".ads";

   ----------------
   -- Object_Dir --
   ----------------

   function Object_Dir (Project_File : Absolute_File;
                        Within       : Absolute_Path) return String
   --  The object dir of the root project in Project_File, or "" if unknown.
   --  gprls gives it first in its object search path. Sample output of
   --  `gprls -v -P /path/to/crate/xxx.gpr`:
   --
   --     GPRLS 25.0.0 (2025-05-16) (x86_64-pc-linux-gnu)
   --     ...
   --     Object Search Path:
   --        /path/to/crate/obj/
   --        /path/to/gnat/lib/gcc/x86_64-pc-linux-gnu/15.2.0//adalib/
   --
   --     Project Search Path:
   --     ...
   --
   --  gprls creates the object dir if the project says so: the folders of
   --  the object dir that are left empty are deleted, but not Within itself
   --  or anything outside it.
   is
      use AAA.Strings;
      Output : AAA.Strings.Vector;
      Code   : constant Integer :=
                 OS_Lib.Subprocess.Unchecked_Spawn_And_Capture
                   ("gprls",
                    Empty_Vector & "-v" & "-P" & Project_File,
                    Output,
                    Err_To_Out => True);
      Result : UString;
   begin
      Trace.Debug ("gprls exited with code" & Code'Image);

      for I in Output.First_Index .. Output.Last_Index - 1 loop
         if Trim (Output (I)) = "Object Search Path:" then
            declare
               Dir : constant String := Trim (Output (I + 1));
            begin
               --  Without the trailing separator that gprls adds

               if Dir'Length > 1 and then Dir (Dir'Last) in '/' | '\' then
                  Result := +Dir (Dir'First .. Dir'Last - 1);
               else
                  Result := +Dir;
               end if;
               exit;
            end;
         end if;
      end loop;

      declare
         Root : constant String := Directories.Canonical_GNAT_Dir (Within);
         Dir  : UString := Result;
      begin
         while Check_Absolute_Path (+Dir)
           and then Directories.Is_Directory (+Dir)
           and then Has_Prefix (Directories.Canonical_GNAT_Dir (+Dir), Root)
           and then Directories.Canonical_GNAT_Dir (+Dir) /= Root
           and then Den.Walk.Ls (+Dir).Is_Empty
         loop
            Directories.Delete_Tree (+Dir);
            Dir := +Directories.Parent (+Dir);
         end loop;
      end;

      return +Result;
   end Object_Dir;

   ------------------
   -- Ada_Compiler --
   ------------------

   function Ada_Compiler (This         : in out Root;
                          Project_File : Relative_File)
                          return Ada_Compiler_Probe
   is
      use AAA.Strings;

      ---------------
      -- Not_Found --
      ---------------

      function Not_Found (Reason : String) return Ada_Compiler_Probe
      is (Found => False, Reason => +Reason);

      Project : constant Absolute_File := Roots.Path (This) / Project_File;

   begin
      for Tool of To_Vector ("gprbuild").Append ("gprls") loop
         if OS_Lib.Subprocess.Locate_In_Path (Tool) = "" then
            return Not_Found (Tool & " not found in PATH");
         end if;
      end loop;

      declare
         Obj : constant String := Object_Dir (Project, Roots.Path (This));
      begin
         if Obj = "" or else not Check_Absolute_Path (Obj) then
            return Not_Found ("gprls did not give the object directory of "
                              & Project_File);
         end if;

         declare
            Project_Dir : constant String :=
                            Directories.Canonical_GNAT_Dir
                              (Directories.Parent (Project));
            Obj_Dir     : constant String :=
                            Directories.Canonical_GNAT_Dir (Obj);

            Build_Tree : Directories.Temp_File;
            --  gprbuild relocates here the object dirs within Project_Dir, so
            --  the probe and its compilation output stay out of the crate,
            --  and are deleted with this folder once out of scope.

            Output : AAA.Strings.Vector;
            Code   : Integer;
         begin
            if not Has_Prefix (Obj_Dir, Project_Dir) then
               return Not_Found ("the object directory of " & Project_File
                                 & " is not within its folder");
            end if;

            declare
               Probe_Dir : constant Absolute_Path :=
                             Build_Tree.Filename
                             & GNAT.OS_Lib.Directory_Separator
                             & Obj_Dir (Project_Dir'Length + 1 .. Obj_Dir'Last)
                             & Probe_Unit;
               --  Where the relocated object dir has the probe source subdir
            begin
               Directories.Create_Tree (Probe_Dir);
               Utils.Text_Files.Write_Lines
                 (Probe_Dir / Probe_Spec,
                  To_Vector ("package " & Probe_Unit & " is end " & Probe_Unit
                             & ";"));
            end;

            Code := OS_Lib.Subprocess.Unchecked_Spawn_And_Capture
              ("gprbuild",
               Empty_Vector
               & "-P" & Project
               & String'("--relocate-build-tree=" & Build_Tree.Filename)
               & String'("--src-subdirs=" & Probe_Unit)
               & "-c" -- Compile only
               & "-u" -- Only the given source
               & "-v" -- Show the command lines
               & Probe_Spec,
               Output,
               Err_To_Out => True);

            --  The compiler is the first word of the command line that
            --  compiles the probe. The path may contain spaces, but not
            --  " -c ". Sample output, with /tree being Build_Tree, for an
            --  object dir "obj", the compilation being a single line (wrapped
            --  here):
            --
            --     Changing to object directory of "Xxx": "/tree/obj/"
            --     /path/to/gnat/bin/gcc -c -x ada -gnatA
            --       -gnatec=/tmp/GPR.1234/GNAT-TEMP-000003.TMP
            --       -gnatem=/tmp/GPR.1234/GNAT-TEMP-000004.TMP
            --       /tree/obj/alire_toolchain_probe/alire_toolchain_probe.ads

            for Line of Output loop
               if Contains (Line, Probe_Spec) and then Contains (Line, " -c ")
               then
                  declare
                     Driver   : constant String := Head (Line, " -c ");
                     Absolute : constant String :=
                                  (if Check_Absolute_Path (Driver)
                                   then Driver
                                   else OS_Lib.Subprocess.Locate_In_Path
                                     (Driver));
                     Executable : constant String :=
                                    (if Absolute /= ""
                                       and then not Directories.Is_File
                                                      (Absolute)
                                     then Absolute & OS_Lib.Exe_Suffix
                                     else Absolute);
                     --  gprbuild gives the driver without the executable
                     --  suffix (e.g., ".exe" on Windows)
                  begin
                     if Absolute = "" then
                        return Not_Found ("gprbuild runs " & Driver
                                          & ", which is not in PATH");
                     else
                        return (Found => True, Driver => +Executable);
                     end if;
                  end;
               end if;
            end loop;

            --  No compilation happened, and gprbuild says why in its own
            --  messages, which include those of the configuration step.
            --  Sample output for an unknown target, the first message being
            --  a single line (wrapped here):
            --
            --     kb: warning: can't find a toolchain for the following
            --       configuration: language 'Ada', target 'xxx', default
            --       runtime
            --     gprbuild: no compiler for "alire_toolchain_probe.ads"

            declare
               Messages : AAA.Strings.Vector;
            begin
               for Line of Output loop
                  if Has_Prefix (Line, "gprbuild:")
                    or else Has_Prefix (Line, "kb:")
                  then
                     Messages.Append (Trim (Line));
                  end if;
               end loop;

               if not Messages.Is_Empty then
                  return Not_Found (Messages.Flatten ("; "));
               end if;
            end;

            return Not_Found ("gprbuild exited with code" & Code'Image
                              & " without stating a reason");
         end;
      end;
   end Ada_Compiler;

end Alire.Roots.Probes;
