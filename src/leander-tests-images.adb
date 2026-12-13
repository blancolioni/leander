with Ada.Directories;
with Ada.Exceptions;
with Ada.Streams;
with Ada.Strings.Unbounded;
with Ada.Text_IO;
with Interfaces;

with GNAT.OS_Lib;

with Leander.Byte_Buffers;

with Leander.Core.Type_Classes;
with Leander.Core.Type_Classes.Serialize;
with Leander.Core.Type_Synonyms;
with Leander.Core.Types.Serialize;
with Leander.Data_Types;
with Leander.Data_Types.Serialize;
with Leander.Environment;
with Leander.Handles;
with Leander.Images;
with Leander.Names;
with Leander.Parser;
with Leander.Primitives;
with Leander.Resources;

with Skit;
with Skit.Combinators;
with Skit.Handles;
with Skit.Handles.Images;

package body Leander.Tests.Images is

   ---------------
   -- Run_Tests --
   ---------------

   procedure Test_Export_Round_Trip;

   procedure Test_Source_Record;
   --  An image is loaded only for exactly the source it records (#183),
   --  as its contents are now (#167).

   procedure Test_Module_Images;
   --  Any module is built from its image, if it has one for its source and
   --  its imports as they are now (#167).

   procedure Test_Cached_Images;
   --  With an image cache, the images of compiled modules are written to
   --  it, one for each source contents, and modules are built from them
   --  (rose#1571).

   Prelude_Source : constant String :=
                      Leander.Resources.Resource_Path & "modules/Prelude.hs";

   procedure Run_Tests is
      Path : constant String := "test_prelude.skix";
   begin
      declare
         H : Leander.Handle := Leander.Create;
      begin
         H.Dump_Module (Path, Prelude_Source, "Prelude");
         H.Close;
      end;

      declare
         Hr             : constant Skit.Handles.Handle :=
                            Skit.Handles.New_Handle (Core_Size => 512 * 1024);
         Caught         : Boolean := False;
         Decoded_Class  : Boolean := False;
         Class_Name_Ok  : Boolean := False;

         procedure On_Annotation
           (Export_Name : String;
            Bytes       : Ada.Streams.Stream_Element_Array);

         -------------------
         -- On_Annotation --
         -------------------

         procedure On_Annotation
           (Export_Name : String;
            Bytes       : Ada.Streams.Stream_Element_Array)
         is
            Prefix : constant String := "class:Prelude:";
         begin
            --  Decode one class annotation directly (bypassing Environment
            --  entirely) to prove Type_Classes.Serialize round-trips a real
            --  Prelude class declaration, independent of the full no-parse
            --  Create path exercised below.
            if not Decoded_Class
              and then Export_Name'Length > Prefix'Length
              and then Export_Name (Export_Name'First
                                     .. Export_Name'First + Prefix'Length - 1)
                       = Prefix
            then
               Decoded_Class := True;
               declare
                  Class : constant Leander.Core.Type_Classes.Reference :=
                            Leander.Core.Type_Classes.Serialize.Decode (Bytes);
               begin
                  Class_Name_Ok := Class.Methods'Length > 0;
               end;
            end if;
         end On_Annotation;

      begin
         Leander.Primitives.Load_Primitives (Hr);
         --  "#error", "#errorChar" and "#errorRaise" are bound specially by
         --  Leander.Handles.Create (they are not among the generic VM
         --  primitives Load_Primitives loads); dummy values satisfy the
         --  imports here since this smoke test never evaluates anything
         --  that would actually call them.
         Hr.Bind ("#error", Skit.Combinators.I);
         Hr.Bind ("#errorChar", Skit.Combinators.I);
         Hr.Bind ("#errorRaise", Skit.Combinators.I);
         begin
            Skit.Handles.Images.Read (Hr, Path, On_Annotation'Access);
         exception
            when others =>
               Caught := True;
         end;
         Test ("Prelude.skix: reads back without error", not Caught);
         Test ("Prelude.skix: a known export is bound",
               not Skit.Is_Undefined (Hr.Lookup ("Prelude.sum")));
         Test ("Prelude.skix: a class-derived export is bound",
               not Skit.Is_Undefined (Hr.Lookup ("Prelude.length")));
         Test ("Prelude.skix: a class annotation was found and decoded",
               Decoded_Class);
         Test ("Prelude.skix: the decoded class has methods",
               Class_Name_Ok);
      end;

      if Ada.Directories.Exists (Path) then
         Ada.Directories.Delete_File (Path);
      end if;

      --  A newtype's whole point is that it has no runtime representation
      --  of its own, and that is regenerated on decode rather than stored:
      --  Data_Types.Serialize drives the Builder, which emits the identity
      --  for a newtype constructor and a Scott-encoded wrapper otherwise.
      --  So the flag itself has to survive the image, or every newtype
      --  value silently grows a wrapper when a module is loaded from one.
      declare
         NT_Path      : constant String := "test_newtype.skix";
         Saw_Newtype  : Boolean := False;
         Saw_Ordinary : Boolean := False;

         procedure On_Data_Type
           (Export_Name : String;
            Bytes       : Ada.Streams.Stream_Element_Array);

         -------------------
         -- On_Data_Type --
         -------------------

         procedure On_Data_Type
           (Export_Name : String;
            Bytes       : Ada.Streams.Stream_Element_Array)
         is
            Prefix : constant String := "datatype:";
         begin
            if Export_Name'Length > Prefix'Length
              and then Export_Name (Export_Name'First
                                     .. Export_Name'First + Prefix'Length - 1)
                       = Prefix
            then
               declare
                  DT : constant Leander.Data_Types.Reference :=
                         Leander.Data_Types.Serialize.Decode (Bytes);
               begin
                  if DT.Is_Newtype then
                     Saw_Newtype := True;
                  else
                     Saw_Ordinary := True;
                  end if;
               end;
            end if;
         end On_Data_Type;

      begin
         declare
            H : Leander.Handle := Leander.Create;
         begin
            H.Load_Module
              ("./share/leander/tests/integration/test_18_newtype.hs");
            H.Dump_Module
              (NT_Path, "./share/leander/tests/integration/test_18_newtype.hs",
               "test_18_newtype");
            H.Close;
         end;

         --  Only the annotations are under test. The values import the
         --  Prelude's, which a bare machine doesn't have (#167).
         Skit.Handles.Images.Read_Annotations
           (NT_Path, On_Data_Type'Access);

         Test ("newtype.skix: the newtype flag survives the image",
               Saw_Newtype);
         Test ("newtype.skix: ordinary data types are still not newtypes",
               Saw_Ordinary);

         if Ada.Directories.Exists (NT_Path) then
            Ada.Directories.Delete_File (NT_Path);
         end if;
      end;

      --  A data type's field labels (#33) are what record construction,
      --  update and patterns in an importing module work from, so they
      --  have to survive the image too.
      declare
         Rec_Path   : constant String := "test_records.skix";
         Labels_Ok  : Boolean := False;
         Plain_Ok   : Boolean := False;

         procedure On_Data_Type
           (Export_Name : String;
            Bytes       : Ada.Streams.Stream_Element_Array);

         -------------------
         -- On_Data_Type --
         -------------------

         procedure On_Data_Type
           (Export_Name : String;
            Bytes       : Ada.Streams.Stream_Element_Array)
         is
            Prefix : constant String := "datatype:";
         begin
            if Export_Name'Length > Prefix'Length
              and then Export_Name (Export_Name'First
                                     .. Export_Name'First + Prefix'Length - 1)
                       = Prefix
            then
               declare
                  DT : constant Leander.Data_Types.Reference :=
                         Leander.Data_Types.Serialize.Decode (Bytes);
                  Name : constant String :=
                           Leander.Core.To_String (DT.Id);
               begin
                  if Name = "Shape" then
                     --  Circle {centre, radius} | Rect {corner, width,
                     --  height} | Dot Point
                     Labels_Ok :=
                       DT.Label_Position (1, "radius") = 2
                       and then DT.Label_Position (2, "height") = 3
                       and then DT.Label_Position (2, "radius") = 0
                       and then DT.Has_Label ("corner");
                     Plain_Ok := DT.Constructor_Labels (3)'Length = 0;
                  end if;
               end;
            end if;
         end On_Data_Type;

      begin
         declare
            H : Leander.Handle := Leander.Create;
         begin
            H.Load_Module
              ("./share/leander/tests/integration/test_51_records.hs");
            H.Dump_Module
              (Rec_Path, "./share/leander/tests/integration/test_51_records.hs",
               "test_51_records");
            H.Close;
         end;

         Skit.Handles.Images.Read_Annotations
           (Rec_Path, On_Data_Type'Access);

         Test ("records.skix: field labels survive the image", Labels_Ok);
         Test ("records.skix: a positional constructor has no labels",
               Plain_Ok);

         if Ada.Directories.Exists (Rec_Path) then
            Ada.Directories.Delete_File (Rec_Path);
         end if;
      end;

      --  Which constructors are infix (#249) is what a derived Show and
      --  Read go by.
      declare
         Infix_Path : constant String := "test_infix.skix";
         Infix_Ok   : Boolean := False;
         Prefix_Ok  : Boolean := False;

         procedure On_Data_Type
           (Export_Name : String;
            Bytes       : Ada.Streams.Stream_Element_Array);

         ------------------
         -- On_Data_Type --
         ------------------

         procedure On_Data_Type
           (Export_Name : String;
            Bytes       : Ada.Streams.Stream_Element_Array)
         is
            Prefix : constant String := "datatype:";
         begin
            if Export_Name'Length > Prefix'Length
              and then Export_Name (Export_Name'First
                                     .. Export_Name'First + Prefix'Length - 1)
                       = Prefix
            then
               declare
                  DT : constant Leander.Data_Types.Reference :=
                         Leander.Data_Types.Serialize.Decode (Bytes);
                  Name : constant String :=
                           Leander.Core.To_String (DT.Id);
               begin
                  if Name = "Tree" then
                     --  Leaf a | Tree a :^: Tree a
                     Infix_Ok := DT.Constructor_Is_Infix (2);
                     Prefix_Ok := not DT.Constructor_Is_Infix (1);
                  end if;
               end;
            end if;
         end On_Data_Type;

      begin
         declare
            H : Leander.Handle := Leander.Create;
         begin
            H.Load_Module
              ("./share/leander/tests/integration/"
               & "test_71_infix_constructors.hs");
            H.Dump_Module
              (Infix_Path,
               "./share/leander/tests/integration/"
               & "test_71_infix_constructors.hs",
               "test_71_infix_constructors");
            H.Close;
         end;

         Skit.Handles.Images.Read_Annotations
           (Infix_Path, On_Data_Type'Access);

         Test ("infix.skix: an infix constructor stays infix", Infix_Ok);
         Test ("infix.skix: a prefix constructor stays prefix", Prefix_Ok);

         if Ada.Directories.Exists (Infix_Path) then
            Ada.Directories.Delete_File (Infix_Path);
         end if;
      end;

      --  Phase 4 integration: Leander.Create looks for a sibling .skix next
      --  to the real Prelude.hs it loads and, if it is fresh and carries the
      --  full declarative-metadata marker (see issue #65), builds Env
      --  straight from the image -- classes, instance facts, data types,
      --  and fixity all decoded rather than reparsed -- and never opens
      --  Prelude.hs at all (Leander.Parser.Load_Module). This
      --  writes to that real resource path (not a scratch path) so a
      --  second, independent Create actually exercises that lookup.
      declare
         Image_Path : constant String :=
                        Leander.Resources.Resource_Path
                        & "modules/Prelude.skix";
         String_Id  : constant Leander.Core.Conid :=
                        Leander.Core.To_Conid ("Prelude.String");
         Had_Synonym : Boolean;
      begin
         if Ada.Directories.Exists (Image_Path) then
            Ada.Directories.Delete_File (Image_Path);
         end if;

         declare
            H1 : Leander.Handle := Leander.Create;
         begin
            H1.Dump_Module (Image_Path, Prelude_Source, "Prelude");
            H1.Close;
         end;

         Test ("Prelude.skix: the image is for this Prelude.hs",
               Leander.Handles.Image_Matches_Source
                 (Image_Path, Prelude_Source));

         --  The Prelude compiled above is still loaded, and would do for
         --  every handle from now on, so the image would never be asked.
         Leander.Parser.Forget_Module ("Prelude");

         --  A type synonym is erased before anything runs, so an image's
         --  values hold no trace of one; it travels as its own annotation
         --  instead.  The table is global and never cleared, so proving
         --  the decode path means emptying it by hand first -- otherwise
         --  the entry left behind by the parse above would answer for it.
         Had_Synonym := Leander.Core.Type_Synonyms.Exists (String_Id);
         Leander.Core.Type_Synonyms.Clear;

         declare
            H2 : Leander.Handle := Leander.Create;
         begin
            Test ("Prelude.skix: the Prelude declares a synonym to begin with",
                  Had_Synonym);
            Test ("Prelude.skix: the Prelude is built from its image",
                  Leander.Parser.Image_Of_Module ("Prelude") /= "");
            Test ("Prelude.skix: a type synonym is restored from the image",
                  Leander.Core.Type_Synonyms.Exists (String_Id));
            Test ("Prelude.skix: Create uses a fresh image transparently",
                  "12", H2.Evaluate ("sum (map (*2) [1,2,3])"));
            Test ("Prelude.skix: dictionary resolution via a primed image",
                  "K", H2.Evaluate ("1 == 1"));
            Test ("Prelude.skix: a Maybe value pattern-matches "
                  & "(reconstructed data type)",
                  "5", H2.Evaluate ("case Just 5 of { Just x -> x; "
                                    & "Nothing -> 0 }"));
            Test ("Prelude.skix: operator fixity restored without parsing "
                  & "(2 + 3 * 4, * binds tighter)",
                  "14", H2.Evaluate ("2 + 3 * 4"));

            --  A REPL completes names from what the module declares, which
            --  an image gives without binding any values (#1578 in Rose).
            declare
               Found : Boolean := False;

               procedure Note (Name : String);

               ----------
               -- Note --
               ----------

               procedure Note (Name : String) is
               begin
                  Found := Found or else Name = "filter";
               end Note;

            begin
               H2.H.Iterate_Names (Note'Access);
               Test ("Prelude.skix: its names can be completed", Found);
            end;

            --  The scenario that motivated generic (dictionary-parameterized)
            --  default methods: a downstream module declares its own
            --  instance of a .skix-loaded class (Eq) and omits a method
            --  with a default ("/="). Before that change, Class_Bindings
            --  was never reconstructed from a .skix image, so this
            --  unconditionally failed to parse; now the default is resolved
            --  from the class's own precompiled generic implementation
            --  (Leander.Environment.Elaborate / Elaborate_Instance), not
            --  from source, so it works here exactly as it does when
            --  Prelude is loaded normally (see leander-tests-integration.adb).
            --  Naming String in a signature only works if the restored
            --  synonym expands; an unexpanded String would not unify with
            --  the [Char] a string literal has.
            H2.Load_Module
              ("./share/leander/tests/integration/test_19_type_synonym.hs");
            Test ("Prelude.skix: a module can name a synonym from the image",
                  "3", H2.Evaluate ("shouted"));

            H2.Load_Module
              ("./share/leander/tests/integration/test_17_default_method.hs");
            Test ("Prelude.skix: a downstream instance omitting a "
                  & "defaulted method still works",
                  "K", H2.Evaluate ("Foo 1 /= Foo 2"));

            --  Issue #66: a module that imports another, against a Prelude
            --  that came from an image rather than from source. The
            --  importing module's own names stay bare while the imported
            --  module's arrive under its name, and the Prelude's stay
            --  unprefixed -- so this is the combination where a
            --  disagreement about keys between the image and the parser
            --  would show up.
            H2.Load_Module
              ("./share/leander/tests/integration/modules/UseShapes.hs");
            Test ("Prelude.skix: a cross-module import resolves against "
                  & "an imaged Prelude",
                  "16", H2.Evaluate ("area (Square 4)"));

            H2.Load_Module
              ("./share/leander/tests/integration/modules/Qualified.hs");
            Test ("Prelude.skix: a qualified name resolves against an "
                  & "imaged Prelude",
                  "27", H2.Evaluate ("qualCircleArea"));

            H2.Close;
         end;

         if Ada.Directories.Exists (Image_Path) then
            Ada.Directories.Delete_File (Image_Path);
         end if;

         --  A handle reads the values of the Prelude it is given, so the
         --  Prelude built from the image now gone can't be given again.
         Leander.Parser.Forget_Module ("Prelude");
      end;

      Test_Export_Round_Trip;
      Test_Source_Record;
      Test_Module_Images;
      Test_Cached_Images;
   end Run_Tests;

   -----------------------------
   -- Test_Export_Round_Trip --
   -----------------------------

   procedure Test_Export_Round_Trip is
      Path   : constant String := "test_hidden.skix";
      Source : constant String :=
                 "./share/leander/tests/integration/modules/Hidden.hs";

      Recorded_Name   : Boolean := False;
      Imports_Prelude : Boolean := False;

      Saw_Meta   : Boolean := False;
      Restricted : Boolean := False;
      Has_Public : Boolean := False;
      Has_Secret : Boolean := False;

      procedure On_Annotation
        (Export_Name : String;
         Bytes       : Ada.Streams.Stream_Element_Array);

      -------------------
      -- On_Annotation --
      -------------------

      procedure On_Annotation
        (Export_Name : String;
         Bytes       : Ada.Streams.Stream_Element_Array)
      is
         package BB renames Leander.Byte_Buffers;
         C : BB.Offset := Bytes'First;
      begin
         if Export_Name /= "__leander_meta__:Hidden" then
            return;
         end if;

         Saw_Meta := True;

         --  Decoded by hand: what is under test is the payload itself.
         if BB.Get_U8 (Bytes, C) = Leander.Images.Version then
            --  The source's content record (#167): its simple name, then
            --  its size and the digest of its contents; then the hash of
            --  it and its imports, and the import declarations.
            Recorded_Name :=
              BB.Get_String (Bytes, C)
                = Ada.Directories.Simple_Name (Source);
            declare
               Size   : constant Interfaces.Unsigned_64 :=
                          BB.Get_U64 (Bytes, C);
               Digest : constant Interfaces.Unsigned_64 :=
                          BB.Get_U64 (Bytes, C);
               Hash   : constant Interfaces.Unsigned_64 :=
                          BB.Get_U64 (Bytes, C);
               Count  : constant Natural := BB.Get_U32 (Bytes, C);
            begin
               pragma Unreferenced (Size, Digest, Hash);
               for I in 1 .. Count loop
                  declare
                     Module : constant String := BB.Get_String (Bytes, C);
                     Alias  : constant String := BB.Get_String (Bytes, C);
                     Qualified : constant Natural := BB.Get_U8 (Bytes, C);
                     Listed    : constant Natural := BB.Get_U8 (Bytes, C);
                     Hiding    : constant Natural := BB.Get_U8 (Bytes, C);
                     Names  : constant Natural := BB.Get_U32 (Bytes, C);
                  begin
                     pragma Unreferenced (Alias, Qualified, Listed, Hiding);
                     Imports_Prelude := Imports_Prelude
                       or else Module = "Prelude";
                     for J in 1 .. Names loop
                        declare
                           Name : constant String :=
                                    BB.Get_String (Bytes, C);
                           Sub  : constant Natural := BB.Get_U8 (Bytes, C);
                        begin
                           pragma Unreferenced (Name, Sub);
                        end;
                     end loop;
                     for J in 1 .. BB.Get_U32 (Bytes, C) loop
                        declare
                           Name : constant String :=
                                    BB.Get_String (Bytes, C);
                        begin
                           pragma Unreferenced (Name);
                        end;
                     end loop;
                  end;
               end loop;
            end;

            Restricted := BB.Get_U8 (Bytes, C) = 0;

            --  The type names, then the value names (#140): "visible" is
            --  a value, and has to be among the second.
            for Space in Leander.Environment.Export_Space loop
               declare
                  use all type Leander.Environment.Export_Space;
                  Count : constant Natural := BB.Get_U32 (Bytes, C);
               begin
                  for I in 1 .. Count loop
                     declare
                        N : constant String := BB.Get_String (Bytes, C);
                     begin
                        if N = "visible" then
                           Has_Public := Space = Value_Names;
                        elsif N = "secret" then
                           Has_Secret := True;
                        end if;
                     end;
                  end loop;
               end;
            end loop;
         end if;
      end On_Annotation;

   begin
      declare
         H : Leander.Handle := Leander.Create;
      begin
         H.Load_Module (Source);
         H.Dump_Module (Path, Source, "Hidden");
         H.Close;
      end;

      --  Only the annotations are under test. The values import the
      --  Prelude's, which a bare machine doesn't have (#167).
      Skit.Handles.Images.Read_Annotations (Path, On_Annotation'Access);

      Test ("skix: a module's meta payload is present", Saw_Meta);
      Test ("skix: the payload names the module's source", Recorded_Name);
      Test ("skix: the payload has the implicit Prelude import",
            Imports_Prelude);
      Test ("skix: an export list survives the image", Restricted);
      Test ("skix: an exported name is in the restored list", Has_Public);
      Test ("skix: an unexported name is not", not Has_Secret);

      if Ada.Directories.Exists (Path) then
         Ada.Directories.Delete_File (Path);
      end if;
   exception
      when E : others =>
         Error ("skix: export round trip",
                Ada.Exceptions.Exception_Message (E));
   end Test_Export_Round_Trip;

   ------------------------
   -- Test_Source_Record --
   ------------------------

   procedure Test_Source_Record is
      Source : constant String := "test_source_record.hs";
      Other  : constant String := "test_source_record_other.hs";
      Image  : constant String := "test_source_record.skix";
      Bare   : constant String := "test_source_record_bare.skix";
      Moved_Dir : constant String := "test_source_record_moved";
      Moved  : constant String :=
                 Moved_Dir & "/test_source_record.hs";
      Module : constant String :=
                 "./share/leander/tests/integration/modules/Hidden.hs";

      procedure Write_Text (Path, Text : String);
      --  Replace the file at Path with Text.

      function Matches (Path : String := Source) return Boolean
      is (Leander.Handles.Image_Matches_Source (Image, Path));

      procedure Set_Time (Path : String; Time : GNAT.OS_Lib.OS_Time);

      procedure Remove (Path : String);

      ------------
      -- Remove --
      ------------

      procedure Remove (Path : String) is
      begin
         if Ada.Directories.Exists (Path) then
            Ada.Directories.Delete_File (Path);
         end if;
      end Remove;

      ----------------
      -- Write_Text --
      ----------------

      procedure Write_Text (Path, Text : String) is
         File : Ada.Text_IO.File_Type;
      begin
         Ada.Text_IO.Create (File, Ada.Text_IO.Out_File, Path);
         Ada.Text_IO.Put (File, Text);
         Ada.Text_IO.Close (File);
      end Write_Text;

      --------------
      -- Set_Time --
      --------------

      procedure Set_Time (Path : String; Time : GNAT.OS_Lib.OS_Time) is
      begin
         GNAT.OS_Lib.Set_File_Last_Modify_Time_Stamp (Path, Time);
      end Set_Time;

   begin
      --  The image's contents are some other module's: only the source
      --  it records is under test.
      Write_Text (Source, "-- one");
      declare
         H : Leander.Handle := Leander.Create;
      begin
         H.Load_Module (Module);
         H.Dump_Module (Image, Source, "Hidden");
         H.Close;
      end;

      Test ("source record: an image is for its own source", Matches);

      Write_Text (Other, "-- one");
      Test ("source record: not for another file of the same contents",
            not Matches (Other));

      Write_Text (Source, "-- one more");
      Test ("source record: not after the source changes size",
            not Matches);

      Write_Text (Source, "-- two");
      Test ("source record: not after it changes and keeps its size",
            not Matches);

      Write_Text (Source, "-- one");
      Test ("source record: again once it is as it was", Matches);

      --  Copying a file or checking it out gives it a time of its own,
      --  but it is the same source.
      Set_Time (Source, GNAT.OS_Lib.GM_Time_Of (2001, 1, 1, 0, 0, 0));
      Test ("source record: still, whatever the time it was written",
            Matches);

      --  A directory of modules may move, or be compiled on one machine
      --  and installed on another (rose#1560): a file of the same name and
      --  contents somewhere else is the same source.
      Ada.Directories.Create_Path (Moved_Dir);
      Write_Text (Moved, "-- one");
      Test ("source record: still, in another directory",
            Matches (Moved));
      Write_Text (Moved, "-- two");
      Test ("source record: not after it changes there",
            not Matches (Moved));

      --  An image with no meta payload at all, as Skit writes one with no
      --  annotations, records no source.
      declare
         Hw : constant Skit.Handles.Handle :=
                Skit.Handles.New_Handle (Core_Size => 1024);
      begin
         Hw.Bind ("n", Skit.To_Object (7));
         Skit.Handles.Images.Write
           (Hw, Bare, [1 => Ada.Strings.Unbounded.To_Unbounded_String ("n")]);
      end;
      Test ("source record: not for an image that records none",
            not Leander.Handles.Image_Matches_Source (Bare, Source));
      Test ("source record: not for an image that isn't there",
            not Leander.Handles.Image_Matches_Source
                  ("no_such_image.skix", Source));
      Test ("source record: not for a source that isn't there",
            not Leander.Handles.Image_Matches_Source
                  (Image, "no_such_source.hs"));

      Remove (Source);
      Remove (Other);
      Remove (Image);
      Remove (Bare);
      Remove (Moved);
      if Ada.Directories.Exists (Moved_Dir) then
         Ada.Directories.Delete_Directory (Moved_Dir);
      end if;
   exception
      when E : others =>
         Error ("source record", Ada.Exceptions.Exception_Message (E));
   end Test_Source_Record;

   ------------------------
   -- Test_Module_Images --
   ------------------------

   procedure Test_Module_Images is
      Fixtures : constant String :=
                   "./share/leander/tests/integration/images/";
      Dir      : constant String := "test_images";
      Base     : constant String := Dir & "/ImgBase.hs";
      Use_Path : constant String := Dir & "/ImgUse.hs";
      Client   : constant String := Dir & "/ImgClient.hs";

      Base_Text : Ada.Strings.Unbounded.Unbounded_String;
      --  ImgBase.hs as it was when its image was written.

      type Name_Access is access constant String;
      Base_Name     : aliased constant String := "ImgBase.hs";
      Use_Name      : aliased constant String := "ImgUse.hs";
      Client_Name   : aliased constant String := "ImgClient.hs";
      Fixture_Names : constant array (1 .. 3) of Name_Access :=
                        [Base_Name'Access, Use_Name'Access,
                         Client_Name'Access];

      function Read_Text (Path : String) return String;
      procedure Write_Text (Path, Text : String);

      function From_Image (Name : String) return Boolean
      is (Leander.Parser.Image_Of_Module (Name) /= "");

      function Imports_From
        (Image  : String;
         Module : String)
         return Boolean;
      --  Whether the image at Image imports one of Module's values.

      function Imports_Generated (Image : String) return Boolean
      is (for some Name of Skit.Handles.Images.Import_Names (Image) =>
            Leander.Names.Is_Generated
              (Ada.Strings.Unbounded.To_String (Name)));
      --  Whether the image at Image imports a name this process made up,
      --  which another process would make up differently.

      ------------------
      -- Imports_From --
      ------------------

      function Imports_From
        (Image  : String;
         Module : String)
         return Boolean
      is
         Prefix : constant String := Module & ".";
      begin
         for Name of Skit.Handles.Images.Import_Names (Image) loop
            declare
               N : constant String := Ada.Strings.Unbounded.To_String (Name);
            begin
               if N'Length > Prefix'Length
                 and then N (N'First .. N'First + Prefix'Length - 1) = Prefix
               then
                  return True;
               end if;
            end;
         end loop;
         return False;
      end Imports_From;

      function Fixities_In (Image : String) return String;
      --  The keys of the operators whose fixities the image at Image
      --  declares, each followed by a space.

      -----------------
      -- Fixities_In --
      -----------------

      function Fixities_In (Image : String) return String is
         Result : Ada.Strings.Unbounded.Unbounded_String;

         procedure On_Annotation
           (Export_Name : String;
            Bytes       : Ada.Streams.Stream_Element_Array);

         -------------------
         -- On_Annotation --
         -------------------

         procedure On_Annotation
           (Export_Name : String;
            Bytes       : Ada.Streams.Stream_Element_Array)
         is
            package BB renames Leander.Byte_Buffers;
            C : BB.Offset := Bytes'First;
         begin
            if Leander.Images.Has_Prefix
              (Export_Name, Leander.Images.Fixity_Prefix)
            then
               for I in 1 .. BB.Get_U32 (Bytes, C) loop
                  declare
                     Op    : constant String := BB.Get_String (Bytes, C);
                     Assoc : constant Natural := BB.Get_U8 (Bytes, C);
                     Prio  : constant Natural := BB.Get_U8 (Bytes, C);
                  begin
                     pragma Unreferenced (Assoc, Prio);
                     Ada.Strings.Unbounded.Append (Result, Op & " ");
                  end;
               end loop;
            end if;
         end On_Annotation;

      begin
         Skit.Handles.Images.Read_Annotations (Image, On_Annotation'Access);
         return Ada.Strings.Unbounded.To_String (Result);
      end Fixities_In;

      function Synonyms_In (Image : String) return String;
      --  The keys of the synonyms the image at Image declares, each
      --  followed by a space.

      -----------------
      -- Synonyms_In --
      -----------------

      function Synonyms_In (Image : String) return String is
         Result : Ada.Strings.Unbounded.Unbounded_String;

         procedure On_Annotation
           (Export_Name : String;
            Bytes       : Ada.Streams.Stream_Element_Array);

         -------------------
         -- On_Annotation --
         -------------------

         procedure On_Annotation
           (Export_Name : String;
            Bytes       : Ada.Streams.Stream_Element_Array)
         is
            package BB renames Leander.Byte_Buffers;
            package TS renames Leander.Core.Types.Serialize;
            C : BB.Offset := Bytes'First;
         begin
            if Leander.Images.Has_Prefix
              (Export_Name, Leander.Images.Synonym_Prefix)
            then
               for I in 1 .. BB.Get_U32 (Bytes, C) loop
                  declare
                     Name  : constant String := BB.Get_String (Bytes, C);
                     Arity : constant Natural := BB.Get_U32 (Bytes, C);
                     Defn  : constant Leander.Core.Types.Reference :=
                               TS.Get (Bytes, C);
                  begin
                     pragma Unreferenced (Arity, Defn);
                     Ada.Strings.Unbounded.Append (Result, Name & " ");
                  end;
               end loop;
            end if;
         end On_Annotation;

      begin
         Skit.Handles.Images.Read_Annotations (Image, On_Annotation'Access);
         return Ada.Strings.Unbounded.To_String (Result);
      end Synonyms_In;

      procedure Forget;
      --  Forget the loaded modules, so that the next load loads them.

      ------------
      -- Forget --
      ------------

      procedure Forget is
      begin
         Leander.Parser.Forget_Module ("ImgBase");
         Leander.Parser.Forget_Module ("ImgUse");
         Leander.Parser.Forget_Module ("ImgClient");
      end Forget;

      ---------------
      -- Read_Text --
      ---------------

      function Read_Text (Path : String) return String is
         use Ada.Strings.Unbounded;
         File   : Ada.Text_IO.File_Type;
         Result : Unbounded_String;
      begin
         Ada.Text_IO.Open (File, Ada.Text_IO.In_File, Path);
         while not Ada.Text_IO.End_Of_File (File) loop
            Append (Result, Ada.Text_IO.Get_Line (File));
            Append (Result, ASCII.LF);
         end loop;
         Ada.Text_IO.Close (File);
         return To_String (Result);
      end Read_Text;

      ----------------
      -- Write_Text --
      ----------------

      procedure Write_Text (Path, Text : String) is
         File : Ada.Text_IO.File_Type;
      begin
         Ada.Text_IO.Create (File, Ada.Text_IO.Out_File, Path);
         Ada.Text_IO.Put (File, Text);
         Ada.Text_IO.Close (File);
      end Write_Text;

   begin
      if Ada.Directories.Exists (Dir) then
         Ada.Directories.Delete_Tree (Dir);
      end if;
      Ada.Directories.Create_Path (Dir);
      for File of Fixture_Names loop
         Write_Text (Dir & "/" & File.all, Read_Text (Fixtures & File.all));
      end loop;
      Base_Text := Ada.Strings.Unbounded.To_Unbounded_String
                     (Read_Text (Base));

      --  Images of ImgBase and of ImgUse, which imports it.
      declare
         H : Leander.Handle := Leander.Create;
      begin
         H.Load_Module (Base, From_Source => True);
         H.Dump_Module (Dir & "/ImgBase.skix", Base, "ImgBase");
         H.Load_Module (Use_Path, From_Source => True);
         H.Dump_Module (Dir & "/ImgUse.skix", Use_Path, "ImgUse");
         H.Close;
      end;

      --  Other modules' values are imported by name, not copied (#167).
      Test ("module image: imports the Prelude's values",
            Imports_From (Dir & "/ImgBase.skix", "Prelude"));
      Test ("module image: imports what it uses of its import",
            Imports_From (Dir & "/ImgUse.skix", "ImgBase"));
      Test ("module image: none of its own",
            not Imports_From (Dir & "/ImgUse.skix", "ImgUse"));

      --  An image carries the fixities its module declares, by operator,
      --  and no other module's (#164).
      Test ("module image: its own fixities",
            Fixities_In (Dir & "/ImgBase.skix") = "ImgBase.|+| ");
      Test ("module image: no other module's fixities",
            Fixities_In (Dir & "/ImgUse.skix") = "");
      Test ("module image: its own synonyms",
            Synonyms_In (Dir & "/ImgBase.skix") = "ImgBase.ImgCount ");
      Test ("module image: no other module's synonyms",
            Synonyms_In (Dir & "/ImgUse.skix") = "");
      Test ("module image: no generated name",
            not Imports_Generated (Dir & "/ImgBase.skix")
            and then not Imports_Generated (Dir & "/ImgUse.skix"));
      Test ("module image: a generated name is one",
            Leander.Names.Is_Generated ("Prelude._1386")
            and then Leander.Names.Is_Generated ("$group_12")
            and then not Leander.Names.Is_Generated ("Prelude..")
            and then not Leander.Names.Is_Generated ("<Eq Int>")
            and then not Leander.Names.Is_Generated ("Prelude.map"));
      Forget;

      declare
         H : Leander.Handle := Leander.Create;
      begin
         H.Load_Module (Use_Path);
         Test ("module image: a module is built from its image",
               From_Image ("ImgUse"));
         Test ("module image: and so is the module it imports",
               From_Image ("ImgBase"));
         Test ("module image: its own values",
               "11", H.Evaluate ("imgUseArea (ImgSquare 3)"));
         Test ("module image: values it reaches in its import",
               "8", H.Evaluate ("imgDouble [ImgSquare 2]"));
         Test ("module image: a value it re-exports",
               "10", H.Evaluate ("imgTotal [ImgRect 2 5]"));

         H.Load_Module (Client);
         Test ("module image: a module importing it is compiled",
               not From_Image ("ImgClient"));
         Test ("module image: and reaches what it re-exports",
               "10", H.Evaluate ("imgClientTotal"));
         Test ("module image: and the instances it derived",
               "K", H.Evaluate ("imgClientEqual"));
         Test ("module image: and an instance it derived for Show",
               "K", H.Evaluate ("imgClientShown"));
         H.Close;
      end;

      --  The modules are loaded once for the process, but each handle has
      --  a machine of its own to read their values into.
      declare
         H : Leander.Handle := Leander.Create;
      begin
         H.Load_Module (Use_Path);
         Test ("module image: another handle reads the values too",
               "13", H.Evaluate ("imgUseArea (ImgRect 2 5) |+| 1"));
         H.Close;
      exception
         when E : others =>
            Error ("module image: another handle",
                   Ada.Exceptions.Exception_Message (E));
      end;

      --  ImgUse's image holds copies of ImgBase's values, so a change to
      --  ImgBase makes both images no good.
      Write_Text (Base,
                  Ada.Strings.Unbounded.To_String (Base_Text)
                  & "imgExtra :: Int" & ASCII.LF
                  & "imgExtra = 1" & ASCII.LF);
      Forget;
      declare
         H : Leander.Handle := Leander.Create;
      begin
         H.Load_Module (Use_Path);
         Test ("module image: not once its source has changed",
               not From_Image ("ImgBase"));
         Test ("module image: nor once a module it imports has",
               not From_Image ("ImgUse"));
         Test ("module image: compiled instead",
               "11", H.Evaluate ("imgUseArea (ImgSquare 3)"));
         H.Close;
      end;

      --  As it was, whatever its time.
      Write_Text (Base, Ada.Strings.Unbounded.To_String (Base_Text));
      Forget;
      declare
         H : Leander.Handle := Leander.Create;
      begin
         H.Load_Module (Use_Path);
         Test ("module image: again once the source is as it was",
               From_Image ("ImgBase") and then From_Image ("ImgUse"));

         --  As --precompile does: an image can only be written from a
         --  compiled module.
         H.Load_Module (Use_Path, From_Source => True);
         Test ("module image: compiled when asked, image or not",
               not From_Image ("ImgUse"));
         Test ("module image: and its values are as they were",
               "11", H.Evaluate ("imgUseArea (ImgSquare 3)"));
         H.Close;
      end;

      Forget;
      Ada.Directories.Delete_Tree (Dir);
   exception
      when E : others =>
         Error ("module image", Ada.Exceptions.Exception_Message (E));
         Forget;
   end Test_Module_Images;

   ------------------------
   -- Test_Cached_Images --
   ------------------------

   procedure Test_Cached_Images is
      Cache  : constant String := "test_cache";
      Source : constant String := "test_cache_sources";
      A_Main : constant String := Source & "/a/CacheMain.hs";
      A_Lib  : constant String := Source & "/a/CacheLib.hs";
      B_Main : constant String := Source & "/b/CacheMain.hs";

      procedure Write_Text (Path, Text : String);

      procedure Forget;

      procedure Clean;

      function From_Cache (Module, Path : String) return Boolean
      is (Leander.Parser.Image_Of_Module (Module) /= ""
          and then Leander.Parser.Image_Of_Module (Module)
            = Leander.Images.Cached_Image_Path (Module, Path));

      function Cached (Module, Path : String) return Boolean
      is (Ada.Directories.Exists
            (Leander.Images.Cached_Image_Path (Module, Path)));

      -----------
      -- Clean --
      -----------

      procedure Clean is
      begin
         if Ada.Directories.Exists (Cache) then
            Ada.Directories.Delete_Tree (Cache);
         end if;
         if Ada.Directories.Exists (Source) then
            Ada.Directories.Delete_Tree (Source);
         end if;
      end Clean;

      ------------
      -- Forget --
      ------------

      procedure Forget is
      begin
         Leander.Parser.Forget_Module ("CacheMain");
         Leander.Parser.Forget_Module ("CacheLib");
      end Forget;

      ----------------
      -- Write_Text --
      ----------------

      procedure Write_Text (Path, Text : String) is
         File : Ada.Text_IO.File_Type;
      begin
         Ada.Directories.Create_Path
           (Ada.Directories.Containing_Directory (Path));
         Ada.Text_IO.Create (File, Ada.Text_IO.Out_File, Path);
         Ada.Text_IO.Put (File, Text);
         Ada.Text_IO.Close (File);
      end Write_Text;

      LF : constant Character := ASCII.LF;

   begin
      Clean;
      Test ("image cache: no path without a cache",
            Leander.Images.Cached_Image_Path ("CacheMain", A_Main) = "");

      Write_Text (A_Lib,
                  "module CacheLib where" & LF
                  & "cacheTwice :: Int -> Int" & LF
                  & "cacheTwice x = x * 2" & LF);
      Write_Text (A_Main,
                  "module CacheMain where" & LF
                  & "import CacheLib" & LF
                  & "cacheValue :: Int" & LF
                  & "cacheValue = cacheTwice 21" & LF);
      Write_Text (B_Main,
                  "module CacheMain where" & LF
                  & "cacheValue :: Int" & LF
                  & "cacheValue = 7" & LF);

      Leander.Images.Set_Cache_Directory (Cache);

      Test ("image cache: one path per module and contents",
            Leander.Images.Cached_Image_Path ("CacheMain", A_Main)
            /= Leander.Images.Cached_Image_Path ("CacheMain", B_Main));
      Test ("image cache: the path is the module's directory",
            Ada.Directories.Containing_Directory
              (Leander.Images.Cached_Image_Path ("CacheMain", A_Main))
            = Ada.Directories.Containing_Directory
              (Leander.Images.Cached_Image_Path ("CacheMain", B_Main)));

      Forget;
      declare
         H : Leander.Handle := Leander.Create;
      begin
         H.Load_Module (A_Main);
         Test ("image cache: compiled the first time",
               Leander.Parser.Image_Of_Module ("CacheMain") = "");
         H.Cache_Images;
         Test ("image cache: the module keeps its own environment",
               "42", H.Evaluate ("cacheValue"));
         H.Close;
      end;

      Test ("image cache: an image of the module",
            Cached ("CacheMain", A_Main));
      Test ("image cache: and of the module it imports",
            Cached ("CacheLib", A_Lib));

      Forget;
      declare
         H : Leander.Handle := Leander.Create;
      begin
         H.Load_Module (A_Main);
         Test ("image cache: the module is built from its cached image",
               From_Cache ("CacheMain", A_Main));
         Test ("image cache: and so is the module it imports",
               From_Cache ("CacheLib", A_Lib));
         Test ("image cache: its value", "42", H.Evaluate ("cacheValue"));
         H.Close;
      end;

      --  A source of the same name elsewhere has an image of its own, and
      --  leaves the first one alone (rose#1494).
      Forget;
      declare
         H : Leander.Handle := Leander.Create;
      begin
         H.Load_Module (B_Main);
         Test ("image cache: another source of the same name is compiled",
               Leander.Parser.Image_Of_Module ("CacheMain") = "");
         H.Cache_Images;
         Test ("image cache: and has its own value",
               "7", H.Evaluate ("cacheValue"));
         H.Close;
      end;
      Test ("image cache: both sources have their images",
            Cached ("CacheMain", A_Main) and then Cached ("CacheMain", B_Main));

      Forget;
      declare
         H : Leander.Handle := Leander.Create;
      begin
         H.Load_Module (A_Main);
         Test ("image cache: the first is still built from its image",
               From_Cache ("CacheMain", A_Main));
         Test ("image cache: with its own value",
               "42", H.Evaluate ("cacheValue"));
         H.Close;
      end;

      --  Writing an image prunes the module's directory to the newest
      --  Cache_Keep.
      declare
         Dir : constant String :=
                 Ada.Directories.Containing_Directory
                   (Leander.Images.Cached_Image_Path ("CacheMain", A_Main));
         Count : Natural := 0;
         Search : Ada.Directories.Search_Type;
         Item   : Ada.Directories.Directory_Entry_Type;

         function Old_Name (Index : Positive) return String
         is (Dir & "/old" & Character'Val (Character'Pos ('a') + Index)
             & ".skix");

      begin
         for Index in 1 .. Leander.Images.Cache_Keep loop
            Write_Text (Old_Name (Index), "not an image");
            GNAT.OS_Lib.Set_File_Last_Modify_Time_Stamp
              (Old_Name (Index),
               GNAT.OS_Lib.GM_Time_Of (2001, 1, Index, 0, 0, 0));
         end loop;
         Leander.Images.Prune_Cache (Dir);

         Ada.Directories.Start_Search (Search, Dir, "*.skix");
         while Ada.Directories.More_Entries (Search) loop
            Ada.Directories.Get_Next_Entry (Search, Item);
            Count := Count + 1;
         end loop;
         Ada.Directories.End_Search (Search);

         Test ("image cache: pruned to the newest",
               Count = Leander.Images.Cache_Keep);
         Test ("image cache: the real images are newest, and stay",
               Cached ("CacheMain", A_Main)
               and then Cached ("CacheMain", B_Main));
         Test ("image cache: the oldest go",
               not Ada.Directories.Exists (Old_Name (1))
               and then not Ada.Directories.Exists (Old_Name (2)));
      end;

      Leander.Images.Set_Cache_Directory ("");
      Forget;
      Clean;
   exception
      when E : others =>
         Error ("image cache", Ada.Exceptions.Exception_Message (E));
         Leander.Images.Set_Cache_Directory ("");
         Forget;
   end Test_Cached_Images;

end Leander.Tests.Images;
