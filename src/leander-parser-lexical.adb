with Ada.Characters.Latin_1;
with Ada.Containers.Vectors;
with Ada.Directories;
with Ada.Streams.Stream_IO;

with Leander.Errors;
with Leander.Parser.Lexer;

package body Leander.Parser.Lexical is

   use Ada.Strings.Unbounded;
   use Leander.Parser.Lexer;

   package Natural_Vectors is
     new Ada.Containers.Vectors (Positive, Natural);

   type Layout_State is
      record
         Next_Raw      : Positive := 1;
         --  The next token of the source to be read.
         Contexts      : Natural_Vectors.Vector;
         --  The open blocks, innermost last: the column of an implicit
         --  block's items, or 0 for an explicit one.
         Open_Pending  : Boolean := False;
         --  A block is to open before Next_Raw: a "{n}" in the Report.
         Close_Pending : Boolean := False;
         --  The block just opened is empty, and its "}" is due.
         Line_Due      : Boolean := False;
         --  Next_Raw starts a line, and has yet to be compared with the
         --  innermost block: an "<n>" in the Report.
      end record;

   type Output_Token is
      record
         Info    : Token_Info;
         Virtual : Boolean;
         Before  : Layout_State;
         --  The layout state that produced this token, for
         --  Close_Implicit_Block to start again from.
      end record;

   package Output_Vectors is
     new Ada.Containers.Vectors (Positive, Output_Token);

   type Session is
      record
         File_Name : Unbounded_String;
         Tokens    : Token_Vectors.Vector;
         State     : Layout_State;
         Buffer    : Output_Vectors.Vector;
         --  The tokens produced and not yet scanned past: the current one
         --  first, then any lookahead.
      end record;

   package Session_Vectors is
     new Ada.Containers.Vectors (Positive, Session);

   Sessions : Session_Vectors.Vector;

   function Is_Open return Boolean
   is (not Sessions.Is_Empty);

   function Output_At (Ahead : Natural) return Output_Token;
   --  The token Ahead places past the current one, or the final
   --  Tok_End_Of_File if that is past the end. Only valid when Is_Open.

   function Token_At (Ahead : Natural) return Token_Info
   is (Output_At (Ahead).Info);

   procedure Generate (S : in out Session);
   --  Add the next token of the stream to S.Buffer: one of the source's,
   --  or one that layout implies (the Report's function L).

   function Is_Final (Item : Output_Token) return Boolean
   is (Item.Info.Kind = Tok_End_Of_File and then not Item.Virtual);

   procedure Push (Name : String; Source : String; Module : Boolean);
   --  Lex Source, report its lexical errors, and make it the current
   --  source. A Module source is a block, unless it starts with "module"
   --  or "{".

   function Read_File (Name : String) return String;
   --  The contents of the file Name, with CR LF turned into LF.

   procedure Skip_To (Stop : Token_Set);

   -----------
   -- Close --
   -----------

   procedure Close is
   begin
      if Is_Open then
         Sessions.Delete_Last;
      end if;
   end Close;

   -----------
   -- Error --
   -----------

   procedure Error (Message : String) is
   begin
      if Is_Open then
         Leander.Errors.Report
           (Tok_File_Name, Tok_Line, Tok_Column, Message);
      else
         Leander.Errors.Report ("", 0, 0, Message);
      end if;
   end Error;

   ------------
   -- Expect --
   ------------

   procedure Expect
     (T          : Token;
      Skip_Up_To : Token_Set)
   is
   begin
      if Tok = T then
         Scan;
      else
         Error ("missing " & Token'Image (T));
         Skip_To (Skip_Up_To + T);
         if Tok = T then
            Scan;
         end if;
      end if;
   end Expect;

   ------------
   -- Expect --
   ------------

   procedure Expect
     (T          : Token;
      Skip_Up_To : Token)
   is
   begin
      Expect (T, Token_Set'[Skip_Up_To]);
   end Expect;

   --------------
   -- Next_Tok --
   --------------

   function Next_Tok (Ahead : Positive := 1) return Token is
   begin
      return (if Is_Open then Token_At (Ahead).Kind else Tok_End_Of_File);
   end Next_Tok;

   ----------
   -- Open --
   ----------

   procedure Open (Name : String) is
   begin
      Push (Name, Read_File (Name), Module => True);
   end Open;

   -----------------
   -- Open_String --
   -----------------

   procedure Open_String (Text : String) is
   begin
      Push ("user input", Text, Module => False);
   end Open_String;

   ----------
   -- Push --
   ----------

   procedure Push (Name : String; Source : String; Module : Boolean) is
      New_Session : Session;
      Problems    : Diagnostic_Vectors.Vector;
   begin
      New_Session.File_Name := To_Unbounded_String (Name);
      Tokenize (Source, New_Session.Tokens, Problems);
      New_Session.State.Open_Pending :=
        Module
        and then New_Session.Tokens.First_Element.Kind
                   not in Tok_Module | Tok_Left_Brace;

      for Problem of Problems loop
         Leander.Errors.Report
           (Name, Problem.Line, Problem.Column, To_String (Problem.Message));
      end loop;

      Sessions.Append (New_Session);
   end Push;

   ---------------
   -- Read_File --
   ---------------

   function Read_File (Name : String) return String is
      use Ada.Streams.Stream_IO;
      File : File_Type;
   begin
      Open (File, In_File, Name);

      declare
         Size   : constant Natural := Natural (Ada.Directories.Size (Name));
         Raw    : String (1 .. Size);
         Result : String (1 .. Size);
         Last   : Natural := 0;
      begin
         String'Read (Stream (File), Raw);
         Close (File);

         for I in Raw'Range loop
            if Raw (I) = Ada.Characters.Latin_1.CR
              and then I < Raw'Last
              and then Raw (I + 1) = Ada.Characters.Latin_1.LF
            then
               null;
            else
               Last := Last + 1;
               Result (Last) := Raw (I);
            end if;
         end loop;

         return Result (1 .. Last);
      end;
   exception
      when others =>
         if Is_Open (File) then
            Close (File);
         end if;
         raise;
   end Read_File;

   ----------
   -- Scan --
   ----------

   procedure Scan is
   begin
      if Is_Open then
         declare
            Current : constant Output_Token := Output_At (0);
            Top     : Session renames Sessions (Sessions.Last_Index);
         begin
            if not Is_Final (Current) then
               Top.Buffer.Delete_First;
            end if;
         end;
      end if;
   end Scan;

   --------------------
   -- Tok_Is_Virtual --
   --------------------

   function Tok_Is_Virtual return Boolean is
   begin
      return Is_Open and then Output_At (0).Virtual;
   end Tok_Is_Virtual;

   --------------------------
   -- Close_Implicit_Block --
   --------------------------

   function Close_Implicit_Block return Boolean is
   begin
      if not Is_Open then
         return False;
      end if;

      declare
         Current : constant Output_Token := Output_At (0);
         Before  : Layout_State := Current.Before;
         Top     : Session renames Sessions (Sessions.Last_Index);
      begin
         if Before.Contexts.Is_Empty
           or else Before.Contexts.Last_Element = 0
         then
            return False;
         end if;

         --  Start again from the state that produced the current token,
         --  with the block closed, so that the tokens after it are laid
         --  out against the blocks that are still open.
         Before.Contexts.Delete_Last;
         Top.State := Before;
         Top.Buffer.Clear;
         Top.Buffer.Append
           (Output_Token'
              (Info    =>
                 (Kind   => Tok_Right_Brace,
                  Text   => Null_Unbounded_String,
                  Line   => Current.Info.Line,
                  Column => Current.Info.Column,
                  Indent => Current.Info.Indent),
               Virtual => True,
               Before  => Before));
         return True;
      end;
   end Close_Implicit_Block;

   ----------------
   -- Open_Block --
   ----------------

   procedure Open_Block is
   begin
      if Tok = Tok_Left_Brace then
         Scan;
      else
         Error ("expected '{'");
      end if;
   end Open_Block;

   -----------------
   -- Close_Block --
   -----------------

   procedure Close_Block is
   begin
      if Tok = Tok_Right_Brace then
         --  An explicit "}" with an implicit block innermost belongs to
         --  an enclosing explicit block, as in "{ n -> m where m = 1 }":
         --  it cannot continue the implicit block, so that block closes
         --  first (parse-error(t)), and the "}" is left for its own
         --  block (#187).
         if not Tok_Is_Virtual and then Close_Implicit_Block then
            null;
         end if;
         Scan;
      elsif Close_Implicit_Block then
         Scan;
      else
         Error ("missing '}'");
         Skip_Item;
         while Tok = Tok_Semi loop
            Scan;
            Skip_Item;
         end loop;
         if Tok = Tok_Right_Brace then
            Scan;
         end if;
      end if;
   end Close_Block;

   ---------------
   -- Skip_Item --
   ---------------

   procedure Skip_Item is
      Depth : Natural := 0;
   begin
      loop
         case Tok is
            when Tok_End_Of_File =>
               exit;
            when Tok_Semi =>
               exit when Depth = 0;
            when Tok_Left_Brace =>
               Depth := Depth + 1;
            when Tok_Right_Brace =>
               exit when Depth = 0;
               Depth := Depth - 1;
            when others =>
               null;
         end case;
         Scan;
      end loop;
   end Skip_Item;

   --------------
   -- Generate --
   --------------

   procedure Generate (S : in out Session) is
      Before : constant Layout_State := S.State;
      St     : Layout_State renames S.State;
      T      : constant Token_Info := S.Tokens (St.Next_Raw);

      function Implicit_Top return Boolean
      is (not St.Contexts.Is_Empty and then St.Contexts.Last_Element /= 0);

      procedure Emit (Kind : Token);
      --  Add a virtual Kind, at T.

      ----------
      -- Emit --
      ----------

      procedure Emit (Kind : Token) is
      begin
         S.Buffer.Append
           (Output_Token'
              (Info    =>
                 (Kind   => Kind,
                  Text   => Null_Unbounded_String,
                  Line   => T.Line,
                  Column => T.Column,
                  Indent => T.Indent),
               Virtual => True,
               Before  => Before));
      end Emit;

   begin
      if St.Open_Pending then
         --  L ({n} : ts): a block at n, if n is further right than the
         --  block it is in; otherwise an empty one, and ts goes on as if
         --  its first token started a line.
         St.Open_Pending := False;
         declare
            N : constant Natural :=
                  (if T.Kind = Tok_End_Of_File then 0 else T.Indent);
            M : constant Natural :=
                  (if St.Contexts.Is_Empty then 0
                   else St.Contexts.Last_Element);
         begin
            if N > M then
               St.Contexts.Append (N);
               St.Line_Due := False;
            else
               St.Close_Pending := True;
               St.Line_Due := T.Kind /= Tok_End_Of_File;
            end if;
         end;
         Emit (Tok_Left_Brace);
         return;
      end if;

      if St.Close_Pending then
         St.Close_Pending := False;
         Emit (Tok_Right_Brace);
         return;
      end if;

      if St.Line_Due then
         --  L (<n> : ts): the next item of the block at n, or the end of
         --  each block further right than n.
         if Implicit_Top then
            if T.Indent = St.Contexts.Last_Element then
               St.Line_Due := False;
               Emit (Tok_Semi);
               return;
            elsif T.Indent < St.Contexts.Last_Element then
               St.Contexts.Delete_Last;
               Emit (Tok_Right_Brace);
               return;
            end if;
         end if;
         St.Line_Due := False;
      end if;

      if T.Kind = Tok_End_Of_File then
         if Implicit_Top then
            St.Contexts.Delete_Last;
            Emit (Tok_Right_Brace);
         else
            S.Buffer.Append (Output_Token'(T, False, Before));
         end if;
         return;
      end if;

      if T.Kind = Tok_Left_Brace then
         St.Contexts.Append (0);
      elsif T.Kind = Tok_Right_Brace
        and then not St.Contexts.Is_Empty
        and then St.Contexts.Last_Element = 0
      then
         St.Contexts.Delete_Last;
      end if;

      S.Buffer.Append (Output_Token'(T, False, Before));

      St.Next_Raw := St.Next_Raw + 1;
      declare
         Next : constant Token_Info := S.Tokens (St.Next_Raw);
      begin
         St.Line_Due :=
           Next.Kind /= Tok_End_Of_File and then Next.Line /= T.Line;
         St.Open_Pending :=
           T.Kind in Tok_Let | Tok_Where | Tok_Do | Tok_Of
           and then Next.Kind /= Tok_Left_Brace;
      end;
   end Generate;

   -------------
   -- Skip_To --
   -------------

   procedure Skip_To (Stop : Token_Set) is
   begin
      while Tok /= Tok_End_Of_File and then not (Tok <= Stop) loop
         Scan;
      end loop;
   end Skip_To;

   -------------
   -- Skip_To --
   -------------

   procedure Skip_To
     (Skip_To_And_Parse : Token_Set;
      Skip_To_And_Stop  : Token_Set)
   is
   begin
      Skip_To (Skip_To_And_Parse & Skip_To_And_Stop);
      if Tok <= Skip_To_And_Stop then
         Scan;
      end if;
   end Skip_To;

   ---------
   -- Tok --
   ---------

   function Tok return Token is
   begin
      return (if Is_Open then Token_At (0).Kind else Tok_End_Of_File);
   end Tok;

   -------------------------
   -- Tok_Character_Value --
   -------------------------

   function Tok_Character_Value return Character is
      Text : constant String := Tok_Text;
   begin
      return (if Tok = Tok_Character_Literal and then Text'Length = 1
              then Text (Text'First)
              else Ada.Characters.Latin_1.NUL);
   end Tok_Character_Value;

   ----------------
   -- Tok_Column --
   ----------------

   function Tok_Column return Natural is
   begin
      return (if Is_Open then Token_At (0).Column else 0);
   end Tok_Column;

   -------------------
   -- Tok_File_Name --
   -------------------

   function Tok_File_Name return String is
   begin
      return (if Is_Open
              then To_String (Sessions (Sessions.Last_Index).File_Name)
              else "");
   end Tok_File_Name;

   ----------------
   -- Tok_Indent --
   ----------------

   function Tok_Indent return Natural is
   begin
      return (if Is_Open then Token_At (0).Indent else 0);
   end Tok_Indent;

   --------------
   -- Tok_Line --
   --------------

   function Tok_Line return Natural is
   begin
      return (if Is_Open then Token_At (0).Line else 0);
   end Tok_Line;

   --------------
   -- Tok_Text --
   --------------

   function Tok_Text return String is
   begin
      return Tok_Text (0);
   end Tok_Text;

   ----------------
   -- Tok_Column --
   ----------------

   function Tok_Column (Ahead : Natural) return Natural is
   begin
      return (if Is_Open then Token_At (Ahead).Column else 0);
   end Tok_Column;

   --------------
   -- Tok_Line --
   --------------

   function Tok_Line (Ahead : Natural) return Natural is
   begin
      return (if Is_Open then Token_At (Ahead).Line else 0);
   end Tok_Line;

   --------------
   -- Tok_Text --
   --------------

   function Tok_Text (Ahead : Natural) return String is
   begin
      return (if Is_Open then To_String (Token_At (Ahead).Text) else "");
   end Tok_Text;

   --------------
   -- Token_At --
   --------------

   function Output_At (Ahead : Natural) return Output_Token is
      Top : Session renames Sessions (Sessions.Last_Index);
   begin
      while Natural (Top.Buffer.Length) <= Ahead
        and then (Top.Buffer.Is_Empty
                  or else not Is_Final (Top.Buffer.Last_Element))
      loop
         Generate (Top);
      end loop;

      return Top.Buffer
        (Positive'Min (Ahead + 1, Top.Buffer.Last_Index));
   end Output_At;

   -------------
   -- Warning --
   -------------

   procedure Warning (Message : String) is
   begin
      if Is_Open then
         Leander.Errors.Report
           (Tok_File_Name, Tok_Line, Tok_Column, Message,
            Is_Warning => True);
      else
         Leander.Errors.Report ("", 0, 0, Message, Is_Warning => True);
      end if;
   end Warning;

end Leander.Parser.Lexical;
