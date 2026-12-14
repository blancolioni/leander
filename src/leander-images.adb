with Ada.Calendar;
with Ada.Directories;

with Leander.Byte_Buffers;
with Leander.Core.Schemes.Serialize;
with Leander.Core.Type_Classes.Serialize;
with Leander.Core.Type_Instances.Serialize;
with Leander.Core.Type_Synonyms;
with Leander.Core.Types.Serialize;
with Leander.Data_Types.Serialize;
with Leander.Names;
with Leander.Parser;
with Leander.Source_Records;
with Leander.Sources;

with Skit.Handles.Images;

package body Leander.Images is

   package BB renames Leander.Byte_Buffers;

   use Ada.Strings.Unbounded;

   Cache_Path : Unbounded_String;
   --  Set_Cache_Directory's directory, or "" for no cache.

   procedure Put_Import
     (W      : in out BB.Writer;
      Import : Leander.Syntax.Modules.Import_Declaration);

   function Get_Import
     (Bytes : Ada.Streams.Stream_Element_Array;
      C     : in out BB.Offset)
      return Leander.Syntax.Modules.Import_Declaration;

   procedure Decode_Synonyms
     (Bytes : Ada.Streams.Stream_Element_Array;
      Env   : Leander.Environment.Reference);
   --  Restore the synonyms Env's image declares: each into the process's
   --  table under its key, and into Env under its own name.

   procedure Apply_Exports
     (Bytes : Ada.Streams.Stream_Element_Array;
      Env   : Leander.Environment.Reference);
   --  The export state and re-exports, from a meta payload.

   procedure Decode_Foreign_Exports
     (Bytes : Ada.Streams.Stream_Element_Array;
      Env   : Leander.Environment.Reference);
   --  Record in Env the foreign exports its image declares, each compiled
   --  to the binding its declaration made (Leander.Names.Export_Binding),
   --  which the image holds already wrapped.

   function To_String
     (Bytes : Ada.Streams.Stream_Element_Array)
      return String;
   --  Bytes, a character each.

   -----------
   -- Apply --
   -----------

   procedure Apply
     (Item : Contents;
      Env  : Leander.Environment.Reference)
   is
      package Data_Type_Vectors is new Ada.Containers.Vectors
        (Positive, Leander.Data_Types.Reference, Leander.Data_Types."=");
      package Type_Class_Vectors is new Ada.Containers.Vectors
        (Positive, Leander.Core.Type_Classes.Reference,
         Leander.Core.Type_Classes."=");
      package Type_Instance_Vectors is new Ada.Containers.Vectors
        (Positive, Leander.Core.Type_Instances.Reference,
         Leander.Core.Type_Instances."=");

      --  Annotations arrive in the order the image stores them, which is
      --  by export name, so data types, classes and instances are held
      --  here and declared in the order Environment.Elaborate itself
      --  needs: data types, then classes, then instances.
      Pending_Data_Types : Data_Type_Vectors.Vector;
      Pending_Classes    : Type_Class_Vectors.Vector;
      Pending_Instances  : Type_Instance_Vectors.Vector;
   begin
      for I in 1 .. Item.Names.Last_Index loop
         declare
            Export_Name : constant String := Item.Names (I);
            Bytes       : constant Ada.Streams.Stream_Element_Array :=
                            Item.Bytes (I);
         begin
            if Has_Prefix (Export_Name, Meta_Prefix) then
               Apply_Exports (Bytes, Env);
            elsif Has_Prefix (Export_Name, Class_Prefix) then
               Pending_Classes.Append
                 (Leander.Core.Type_Classes.Serialize.Decode (Bytes));
            elsif Has_Prefix (Export_Name, Data_Type_Prefix) then
               Pending_Data_Types.Append
                 (Leander.Data_Types.Serialize.Decode (Bytes));
            elsif Has_Prefix (Export_Name, Instance_Prefix) then
               Pending_Instances.Append
                 (Leander.Core.Type_Instances.Serialize.Decode (Bytes));
            elsif Has_Prefix (Export_Name, Fixity_Prefix) then
               declare
                  C     : BB.Offset := Bytes'First;
                  Count : constant Natural := BB.Get_U32 (Bytes, C);
               begin
                  for J in 1 .. Count loop
                     declare
                        Op    : constant String := BB.Get_String (Bytes, C);
                        Assoc : constant Natural := BB.Get_U8 (Bytes, C);
                        Prio  : constant Natural := BB.Get_U8 (Bytes, C);
                     begin
                        Leander.Parser.Add_Fixity
                          (Op, Env.Name, Assoc, Prio);
                     end;
                  end loop;
               end;
            elsif Has_Prefix (Export_Name, Synonym_Prefix) then
               Decode_Synonyms (Bytes, Env);
            elsif Has_Prefix (Export_Name, Foreign_Export_Prefix) then
               Decode_Foreign_Exports (Bytes, Env);
            else
               --  Exported under its link name; typed under its own.
               Env.Set_Scheme
                 (Env.Local_Name (Export_Name),
                  Leander.Core.Schemes.Serialize.Decode (Bytes));
            end if;
         end;
      end loop;

      --  The Prelude's environment starts out with the built-in types
      --  (Leander.Environment.Prelude.Create), which its image declares
      --  as well, so one that is already there is skipped.
      for DT of Pending_Data_Types loop
         if not Env.Exists
           (Leander.Names.Leander_Name (DT.Id),
            Leander.Environment.Type_Constructor)
         then
            Env.Data_Type (DT);
         end if;
      end loop;

      for C of Pending_Classes loop
         if not Env.Exists
           (Leander.Names.Leander_Name (C.Id),
            Leander.Environment.Class_Binding)
         then
            Env.Type_Class (C);
         end if;
      end loop;

      for Inst of Pending_Instances loop
         Env.Type_Instance
           (Class_Id      => Inst.Predicate.Class_Id,
            Constraints   => Inst.Qualifier.Predicates,
            Instance_Type => Inst.Predicate.Get_Type,
            Bindings      => null);
      end loop;
   end Apply;

   -------------------
   -- Apply_Exports --
   -------------------

   procedure Apply_Exports
     (Bytes : Ada.Streams.Stream_Element_Array;
      Env   : Leander.Environment.Reference)
   is
      C : BB.Offset := Bytes'First;
   begin
      --  The header, which Read has already decoded.
      if BB.Get_U8 (Bytes, C) /= Version then
         raise Constraint_Error;
      end if;
      declare
         Source : constant String := BB.Get_String (Bytes, C);
         Size   : constant Interfaces.Unsigned_64 := BB.Get_U64 (Bytes, C);
         Digest : constant Interfaces.Unsigned_64 := BB.Get_U64 (Bytes, C);
         Hash   : constant Interfaces.Unsigned_64 := BB.Get_U64 (Bytes, C);
         Count  : constant Natural := BB.Get_U32 (Bytes, C);
      begin
         pragma Unreferenced (Source, Size, Digest, Hash);
         for I in 1 .. Count loop
            declare
               Import : constant Leander.Syntax.Modules.Import_Declaration :=
                          Get_Import (Bytes, C);
            begin
               pragma Unreferenced (Import);
            end;
         end loop;
      end;

      declare
         Restricted : constant Boolean := BB.Get_U8 (Bytes, C) = 0;
      begin
         if Restricted then
            Env.Start_Exports;
         end if;
         for Space in Leander.Environment.Export_Space loop
            declare
               Count : constant Natural := BB.Get_U32 (Bytes, C);
            begin
               for I in 1 .. Count loop
                  declare
                     Name : constant String := BB.Get_String (Bytes, C);
                  begin
                     if Restricted then
                        Env.Add_Export (Name, Space);
                     end if;
                  end;
               end loop;
            end;
         end loop;
      end;

      for Space in Leander.Environment.Export_Space loop
         declare
            Count : constant Natural := BB.Get_U32 (Bytes, C);
         begin
            for I in 1 .. Count loop
               declare
                  Name : constant String := BB.Get_String (Bytes, C);
                  Key  : constant String := BB.Get_String (Bytes, C);
               begin
                  Env.Add_Reexport (Name, Key, Space);
               end;
            end loop;
         end;
      end loop;
   end Apply_Exports;

   ---------------------
   -- Cache_Directory --
   ---------------------

   function Cache_Directory return String is
   begin
      return To_String (Cache_Path);
   end Cache_Directory;

   -----------------------
   -- Cached_Image_Path --
   -----------------------

   function Cached_Image_Path
     (Module      : String;
      Source_Path : String)
      return String
   is
      use type Interfaces.Unsigned_64;
      Hex : constant String := "0123456789abcdef";
   begin
      if Cache_Path = Null_Unbounded_String then
         return "";
      end if;

      declare
         D    : Interfaces.Unsigned_64 :=
                  Leander.Source_Records.Add
                    (Leander.Source_Records.Empty_Digest,
                     Leander.Source_Records.Content_Record (Source_Path));
         Text : String (1 .. 16);
      begin
         for Ch of reverse Text loop
            Ch := Hex (Natural (D mod 16) + 1);
            D := Interfaces.Shift_Right (D, 4);
         end loop;
         return Ada.Directories.Compose
           (Ada.Directories.Compose (To_String (Cache_Path), Module),
            Text, "skix");
      end;
   exception
      when others =>
         return "";
   end Cached_Image_Path;

   ----------------------------
   -- Decode_Foreign_Exports --
   ----------------------------

   procedure Decode_Foreign_Exports
     (Bytes : Ada.Streams.Stream_Element_Array;
      Env   : Leander.Environment.Reference)
   is
      package TS renames Leander.Core.Types.Serialize;
      C     : BB.Offset := Bytes'First;
      Count : constant Natural := BB.Get_U32 (Bytes, C);
   begin
      for I in 1 .. Count loop
         declare
            Name      : constant String := BB.Get_String (Bytes, C);
            Signature : constant Leander.Core.Types.Reference :=
                          TS.Get (Bytes, C);
         begin
            --  An image is read only with the imports it was written
            --  with, which brought no export of this name; but if one
            --  did, the first stands, as an import's does.
            if not Env.Has_Foreign_Export (Name) then
               Env.Foreign_Export
                 (Name, Leander.Names.Export_Binding (Name), Signature);
            end if;
         end;
      end loop;
   end Decode_Foreign_Exports;

   ---------------------
   -- Decode_Synonyms --
   ---------------------

   procedure Decode_Synonyms
     (Bytes : Ada.Streams.Stream_Element_Array;
      Env   : Leander.Environment.Reference)
   is
      package TS renames Leander.Core.Types.Serialize;
      C  : BB.Offset := Bytes'First;
      Cn : constant Natural := BB.Get_U32 (Bytes, C);
   begin
      for I in 1 .. Cn loop
         declare
            Name  : constant String := BB.Get_String (Bytes, C);
            Arity : constant Natural := BB.Get_U32 (Bytes, C);
            Defn  : constant Leander.Core.Types.Reference := TS.Get (Bytes, C);
         begin
            Leander.Core.Type_Synonyms.Add_Expanded
              (Leander.Core.To_Conid (Name), Arity, Defn);
            Env.Type_Synonym (Env.Local_Name (Name));
         end;
      end loop;
   end Decode_Synonyms;

   ---------------------
   -- Encode_Fixities --
   ---------------------

   function Encode_Fixities
     (Module : String)
      return Ada.Streams.Stream_Element_Array
   is
      Entries : constant Leander.Parser.Fixity_Entry_Array :=
                  Leander.Parser.All_Fixities;
      Count   : Natural := 0;
      W       : BB.Writer;
   begin
      for E of Entries loop
         if To_String (E.Module) = Module then
            Count := Count + 1;
         end if;
      end loop;

      W.Put_U32 (Count);
      for E of Entries loop
         if To_String (E.Module) = Module then
            W.Put_String (To_String (E.Operator));
            W.Put_U8 (E.Associativity);
            W.Put_U8 (E.Priority);
         end if;
      end loop;
      return W.To_Bytes;
   end Encode_Fixities;

   -----------------
   -- Encode_Meta --
   -----------------

   function Encode_Meta
     (Source_Path : String;
      Module_Hash : Interfaces.Unsigned_64;
      Imports     : Import_Array;
      Env         : Leander.Environment.Reference)
      return Ada.Streams.Stream_Element_Array
   is
      W : BB.Writer;
   begin
      W.Put_U8 (Version);
      for B of Leander.Source_Records.Content_Record (Source_Path) loop
         W.Put_U8 (Natural (B));
      end loop;
      W.Put_U64 (Module_Hash);

      W.Put_U32 (Imports'Length);
      for Import of Imports loop
         Put_Import (W, Import);
      end loop;

      W.Put_U8 (Boolean'Pos (Env.Exports_Everything));
      for Space in Leander.Environment.Export_Space loop
         declare
            Exported : constant Leander.Names.Name_Array :=
                         Env.Export_Names (Space);
         begin
            W.Put_U32 (Exported'Length);
            for N of Exported loop
               W.Put_String (Leander.Names.To_String (N));
            end loop;
         end;
      end loop;

      for Space in Leander.Environment.Export_Space loop
         declare
            Names : constant Leander.Names.Name_Array :=
                      Env.Reexported_Names (Space);
         begin
            W.Put_U32 (Names'Length);
            for N of Names loop
               declare
                  Name : constant String := Leander.Names.To_String (N);
               begin
                  W.Put_String (Name);
                  W.Put_String (Env.Reexport_Key (Name, Space));
               end;
            end loop;
         end;
      end loop;

      return W.To_Bytes;
   end Encode_Meta;

   ----------------------------
   -- Encode_Foreign_Exports --
   ----------------------------

   function Encode_Foreign_Exports
     (Env : Leander.Environment.Reference)
      return Ada.Streams.Stream_Element_Array
   is
      package TS renames Leander.Core.Types.Serialize;
      Names : constant Leander.Names.Name_Array := Env.Foreign_Export_Names;
      Own   : Natural := 0;
      W     : BB.Writer;
   begin
      for Name of Names loop
         if Env.Foreign_Export_Module (Leander.Names.To_String (Name))
           = Env.Name
         then
            Own := Own + 1;
         end if;
      end loop;

      W.Put_U32 (Own);
      for Name of Names loop
         declare
            Export : constant String := Leander.Names.To_String (Name);
         begin
            if Env.Foreign_Export_Module (Export) = Env.Name then
               W.Put_String (Export);
               TS.Put (W, Env.Foreign_Export_Type (Export));
            end if;
         end;
      end loop;
      return W.To_Bytes;
   end Encode_Foreign_Exports;

   ---------------------
   -- Encode_Synonyms --
   ---------------------

   function Encode_Synonyms
     (Env : Leander.Environment.Reference)
      return Ada.Streams.Stream_Element_Array
   is
      package TS renames Leander.Core.Types.Serialize;
      Names : constant Leander.Names.Name_Array := Env.Own_Synonyms;
      W     : BB.Writer;
   begin
      W.Put_U32 (Names'Length);
      for Name of Names loop
         declare
            Key : constant Leander.Core.Conid :=
                    Leander.Core.To_Conid
                      (Env.Canonical_Name (Leander.Names.To_String (Name)));
         begin
            W.Put_String (Leander.Core.To_String (Key));
            W.Put_U32 (Leander.Core.Type_Synonyms.Arity (Key));
            TS.Put (W, Leander.Core.Type_Synonyms.Definition (Key));
         end;
      end loop;
      return W.To_Bytes;
   end Encode_Synonyms;

   ----------------
   -- Get_Import --
   ----------------

   function Get_Import
     (Bytes : Ada.Streams.Stream_Element_Array;
      C     : in out BB.Offset)
      return Leander.Syntax.Modules.Import_Declaration
   is
      Module    : constant String := BB.Get_String (Bytes, C);
      Alias     : constant String := BB.Get_String (Bytes, C);
      Qualified : constant Boolean := BB.Get_U8 (Bytes, C) /= 0;
      Name_List : constant Boolean := BB.Get_U8 (Bytes, C) /= 0;
      Hiding    : constant Boolean := BB.Get_U8 (Bytes, C) /= 0;
   begin
      return Import : Leander.Syntax.Modules.Import_Declaration do
         Import.Start_Import (Module, Qualified);
         if Alias /= "" then
            Import.Set_Alias (Alias);
         end if;
         if Name_List then
            Import.Start_Name_List (Hiding);
         end if;
         declare
            Count : constant Natural := BB.Get_U32 (Bytes, C);
         begin
            for I in 1 .. Count loop
               declare
                  Name        : constant String := BB.Get_String (Bytes, C);
                  Subordinate : constant Boolean :=
                                  BB.Get_U8 (Bytes, C) /= 0;
               begin
                  Import.Add_Name (Name, Subordinate);
               end;
            end loop;
         end;
         declare
            Count : constant Natural := BB.Get_U32 (Bytes, C);
         begin
            for I in 1 .. Count loop
               Import.Add_Wildcard_Name (BB.Get_String (Bytes, C));
            end loop;
         end;
      end return;
   end Get_Import;

   ----------------
   -- Image_Path --
   ----------------

   function Image_Path (Source_Path : String) return String is
   begin
      return Ada.Directories.Compose
        (Ada.Directories.Containing_Directory
           (Ada.Directories.Full_Name (Source_Path)),
         Ada.Directories.Base_Name (Source_Path),
         "skix");
   end Image_Path;

   -------------
   -- Imports --
   -------------

   function Imports (Item : Contents) return Import_Array is
   begin
      return Result : Import_Array (1 .. Item.Imports.Last_Index) do
         for I in Result'Range loop
            Result (I) := Item.Imports (I);
         end loop;
      end return;
   end Imports;

   ------------
   -- Is_For --
   ------------

   function Is_For
     (Item        : Contents;
      Source_Path : String)
      return Boolean
   is
   begin
      return Leander.Sources.Exists (Source_Path)
        and then To_String (Item.Source)
                   = To_String
                       (Leander.Source_Records.Content_Record (Source_Path));
   exception
      when others =>
         return False;
   end Is_For;

   --------------------
   -- Matches_Source --
   --------------------

   function Matches_Source
     (Image_Path  : String;
      Source_Path : String)
      return Boolean
   is
      Item : Contents;
   begin
      Read (Image_Path, Item);
      return Item.Is_Valid and then Item.Is_For (Source_Path);
   end Matches_Source;

   -----------------
   -- Prune_Cache --
   -----------------

   procedure Prune_Cache (Module_Directory : String) is
      use Ada.Directories;

      type Image_Entry is
         record
            Name : Unbounded_String;
            Time : Ada.Calendar.Time;
         end record;

      function Newer (Left, Right : Image_Entry) return Boolean
      is (Ada.Calendar.">" (Left.Time, Right.Time));

      package Image_Entry_Vectors is
        new Ada.Containers.Vectors (Positive, Image_Entry);
      package Sorting is new Image_Entry_Vectors.Generic_Sorting (Newer);

      Entries : Image_Entry_Vectors.Vector;
      Search  : Search_Type;
      Item    : Directory_Entry_Type;
   begin
      Start_Search (Search, Module_Directory, "*.skix",
                    [Ordinary_File => True, others => False]);
      while More_Entries (Search) loop
         Get_Next_Entry (Search, Item);
         Entries.Append
           (Image_Entry'
              (Name => To_Unbounded_String (Full_Name (Item)),
               Time => Modification_Time (Item)));
      end loop;
      End_Search (Search);

      if Entries.Last_Index > Cache_Keep then
         --  Newest first, so the oldest are at the end.
         Sorting.Sort (Entries);
         for Index in Cache_Keep + 1 .. Entries.Last_Index loop
            Delete_File (To_String (Entries (Index).Name));
         end loop;
      end if;
   exception
      when others =>
         null;
   end Prune_Cache;

   ----------------
   -- Put_Import --
   ----------------

   procedure Put_Import
     (W      : in out BB.Writer;
      Import : Leander.Syntax.Modules.Import_Declaration)
   is
      Module : constant String := Import.Module_Name;
      Alias  : constant String := Import.Alias;
   begin
      W.Put_String (Module);
      W.Put_String (if Alias = Module then "" else Alias);
      W.Put_U8 (Boolean'Pos (Import.Is_Qualified));
      W.Put_U8 (Boolean'Pos (Import.Has_Name_List));
      W.Put_U8 (Boolean'Pos (Import.Is_Hiding));
      W.Put_U32 (Import.Name_Count);
      for I in 1 .. Import.Name_Count loop
         W.Put_String (Import.Name (I));
         W.Put_U8 (Boolean'Pos (Import.Is_Subordinate (I)));
      end loop;
      W.Put_U32 (Import.Wildcard_Count);
      for I in 1 .. Import.Wildcard_Count loop
         W.Put_String (Import.Wildcard (I));
      end loop;
   end Put_Import;

   ----------
   -- Read --
   ----------

   procedure Read
     (Image_Path : String;
      Item       : out Contents)
   is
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
         use type Ada.Streams.Stream_Element_Offset;
      begin
         Item.Names.Append (Export_Name);
         Item.Bytes.Append (Bytes);

         if Has_Prefix (Export_Name, Meta_Prefix)
           and then Bytes'Length > 0
           and then Natural (Bytes (Bytes'First)) = Version
         then
            declare
               C     : BB.Offset := Bytes'First + 1;
               Start : constant BB.Offset := C;
            begin
               --  The content record: the source's name, size and digest.
               declare
                  Source : constant String := BB.Get_String (Bytes, C);
                  Size   : constant Interfaces.Unsigned_64 :=
                             BB.Get_U64 (Bytes, C);
                  Digest : constant Interfaces.Unsigned_64 :=
                             BB.Get_U64 (Bytes, C);
               begin
                  pragma Unreferenced (Source, Size, Digest);
               end;
               Item.Source :=
                 To_Unbounded_String (To_String (Bytes (Start .. C - 1)));
               Item.Module_Hash := BB.Get_U64 (Bytes, C);
               declare
                  Count : constant Natural := BB.Get_U32 (Bytes, C);
               begin
                  for I in 1 .. Count loop
                     Item.Imports.Append (Get_Import (Bytes, C));
                  end loop;
               end;
               Item.Valid := True;
            end;
         end if;
      end On_Annotation;

   begin
      Item := (others => <>);
      if Ada.Directories.Exists (Image_Path) then
         Skit.Handles.Images.Read_Annotations
           (Image_Path, On_Annotation'Access);
      end if;
   exception
      when others =>
         Item := (others => <>);
   end Read;

   -------------------------
   -- Set_Cache_Directory --
   -------------------------

   procedure Set_Cache_Directory (Path : String) is
   begin
      Cache_Path := To_Unbounded_String (Path);
   end Set_Cache_Directory;

   ---------------
   -- To_String --
   ---------------

   function To_String
     (Bytes : Ada.Streams.Stream_Element_Array)
      return String
   is
      Index : Natural := 0;
   begin
      return Result : String (1 .. Bytes'Length) do
         for B of Bytes loop
            Index := Index + 1;
            Result (Index) := Character'Val (B);
         end loop;
      end return;
   end To_String;

end Leander.Images;
