with Ada.Streams;
with Interfaces;

with Leander.Environment;
with Leander.Syntax.Modules;

private with Ada.Containers.Indefinite_Vectors;
private with Ada.Containers.Vectors;
private with Ada.Strings.Unbounded;

package Leander.Images is

   --  A module's image is a Skit module image of its compiled values
   --  (skit/docs/module-image-format.md), written beside its source by
   --  --precompile. What the module declares travels in the image's
   --  annotations, which Skit keeps but never reads, and this package is
   --  their format. The parser builds a module's environment from them
   --  once per process (Leander.Parser.Load_Module), and each handle
   --  reads the values into its own machine (Leander.Handles).
   --
   --  Declarations with no export of their own (classes, data types,
   --  instances, fixity, synonyms, the meta payload) are exported under
   --  synthetic names, bound to a placeholder, so that they have an
   --  annotation to travel in. They are namespaced by module, so images
   --  loaded into one machine don't collide.

   Version : constant := 11;
   --  The meta payload's version.
   --  1: a bare version byte, meaning only "this image covers everything".
   --  2: that byte followed by the module's export state.
   --  3: as 2, with the export list split into its type names and its
   --     value names (#140).
   --  4: the version byte, then the source the image was compiled from,
   --     then the export state as in 3 (#183).
   --  5: as 4, with values bound under their link names (#166).
   --  6: the source is recorded by contents rather than time, followed by
   --     a hash of it and of everything it imports, the module's import
   --     declarations, and after the export state its re-exports (#167).
   --  7: as 6, with another module's values imported by name rather than
   --     copied, so an older reader can't load it.
   --  8: as 7, with only the module's own fixities, keyed by operator,
   --     rather than the whole process's table (#164).
   --  9: as 8, with only the module's own synonyms, by key (#164).
   --  10: as 9, with the source recorded by its simple name rather than
   --      its full name, so that an image survives its directory moving
   --      (rose#1560).
   --  11: as 10, with the module's own foreign exports (ADR 0004).
   --  An image of any other version is ignored, and the source compiled.

   Class_Prefix     : constant String := "class:";
   Data_Type_Prefix : constant String := "datatype:";
   Instance_Prefix  : constant String := "instance:";
   Fixity_Prefix    : constant String := "fixity:";
   Synonym_Prefix   : constant String := "synonym:";
   Meta_Prefix      : constant String := "__leander_meta__:";
   Foreign_Export_Prefix : constant String := "foreign-export:";

   function Has_Prefix (S, Prefix : String) return Boolean
   is (S'Length >= Prefix'Length
       and then S (S'First .. S'First + Prefix'Length - 1) = Prefix);

   function Image_Path (Source_Path : String) return String;
   --  The image of the source at Source_Path: the same directory and base
   --  name, with the extension "skix".

   --  The image cache (rose#1571). A program that compiles modules a user
   --  keeps anywhere, such as the leander command running a main, can
   --  keep their images in one directory of its own rather than beside
   --  their sources, which it may not be able to write. A module whose
   --  source has no usable image beside it is looked for there too
   --  (Leander.Parser.Load_Module), and Leander.Handles.Cache_Images
   --  writes the images of the modules that had to be compiled.
   --
   --  An image is kept as <Module>/<digest>.skix, the digest being that
   --  of the source's content record (Leander.Source_Records), in 16 hex
   --  digits. Sources of the same name in different directories, or one
   --  source as it was before an edit and after it, have images of their
   --  own, and running each in turn compiles neither again. The source's
   --  full name plays no part: it depends on how the source was reached,
   --  and on Rose two directories can give the same one (rose#1494).
   --  Whether the modules it imports are as they were is checked when the
   --  image is loaded, as for an image beside its source.

   Cache_Keep : constant := 8;
   --  How many images of one module the cache keeps: writing another
   --  deletes the oldest beyond these.

   procedure Set_Cache_Directory (Path : String);
   --  Keep images in Path, which need not exist yet. "", the default,
   --  means no cache.

   function Cache_Directory return String;
   --  The directory set by Set_Cache_Directory.

   function Cached_Image_Path
     (Module      : String;
      Source_Path : String)
      return String;
   --  Where the cache keeps the image of Module compiled from the source
   --  at Source_Path, or "" if there is no cache or the source can't be
   --  read.

   procedure Prune_Cache (Module_Directory : String);
   --  Delete all but the newest Cache_Keep images in Module_Directory, a
   --  module's directory in the cache. Raises nothing: a cache that can't
   --  be pruned is left as it is.

   type Import_Array is
     array (Positive range <>) of Leander.Syntax.Modules.Import_Declaration;

   function Encode_Meta
     (Source_Path : String;
      Module_Hash : Interfaces.Unsigned_64;
      Imports     : Import_Array;
      Env         : Leander.Environment.Reference)
      return Ada.Streams.Stream_Element_Array;
   --  The meta payload for Env, compiled from Source_Path, whose import
   --  declarations were Imports. Module_Hash is the hash of the source and
   --  of every module it imports (Leander.Parser.Module_Hash).

   function Encode_Fixities
     (Module : String)
      return Ada.Streams.Stream_Element_Array;
   --  The fixity declarations Module made. An importer finds the fixity of
   --  an operator another module declared in that module's image (#164).

   function Encode_Synonyms
     (Env : Leander.Environment.Reference)
      return Ada.Streams.Stream_Element_Array;
   --  The type synonyms Env declares, by key (#164). A synonym is erased
   --  before anything runs, so the values hold no trace of one, but a
   --  module that imports this one may name it.

   function Encode_Foreign_Exports
     (Env : Leander.Environment.Reference)
      return Ada.Streams.Stream_Element_Array;
   --  The foreign exports Env declares itself, by name, with their types
   --  (ADR 0004). Those of the modules it imports travel in their own
   --  images, and come in with the imports.

   type Contents is tagged private;
   --  An image's annotations, read but not applied.

   procedure Read
     (Image_Path : String;
      Item       : out Contents);
   --  Read the annotations of the image at Image_Path, but no values.
   --  Raises nothing: an image that is missing, unreadable or of another
   --  version is not Is_Valid.

   function Is_Valid (Item : Contents) return Boolean;

   function Is_For
     (Item        : Contents;
      Source_Path : String)
      return Boolean
     with Pre => Item.Is_Valid;
   --  Whether the image was written for the source at Source_Path as it
   --  is now: the same file, with the same contents. False if the source
   --  can't be read.

   function Module_Hash (Item : Contents) return Interfaces.Unsigned_64
     with Pre => Item.Is_Valid;
   --  The hash of the module's source and its imports when it was written.

   function Imports (Item : Contents) return Import_Array
     with Pre => Item.Is_Valid;
   --  The module's import declarations, the implicit Prelude import
   --  included, in the order they were made.

   procedure Apply
     (Item : Contents;
      Env  : Leander.Environment.Reference)
     with Pre => Item.Is_Valid;
   --  Declare in Env what the image says its module declares: data types,
   --  classes, instances, the types of its values, its export list and
   --  re-exports, and its foreign exports; and add its fixity and
   --  synonyms to the process's tables.
   --  Env's imports must already be in place, since a re-export names a
   --  key one of them brought.

   function Matches_Source
     (Image_Path  : String;
      Source_Path : String)
      return Boolean;
   --  Whether there is a valid image at Image_Path for the source at
   --  Source_Path as it is now. Whether the modules it imports are as they
   --  were is for the loader to say, once it has loaded them.

private

   package String_Vectors is
     new Ada.Containers.Indefinite_Vectors (Positive, String);

   package Byte_Vectors is
     new Ada.Containers.Indefinite_Vectors
       (Positive, Ada.Streams.Stream_Element_Array,
        Ada.Streams."=");

   package Import_Vectors is
     new Ada.Containers.Vectors
       (Positive, Leander.Syntax.Modules.Import_Declaration,
        Leander.Syntax.Modules."=");

   type Contents is tagged
      record
         Valid       : Boolean := False;
         Source      : Ada.Strings.Unbounded.Unbounded_String;
         --  The source's content record, a character per byte.
         Module_Hash : Interfaces.Unsigned_64 := 0;
         Imports     : Import_Vectors.Vector;
         Names       : String_Vectors.Vector;
         Bytes       : Byte_Vectors.Vector;
         --  Every annotation: its export name, and its bytes.
      end record;

   function Is_Valid (Item : Contents) return Boolean
   is (Item.Valid);

   function Module_Hash (Item : Contents) return Interfaces.Unsigned_64
   is (Item.Module_Hash);

end Leander.Images;
