with Ada.Strings.Fixed;
with Ada.Unchecked_Deallocation;

with Leander.Errors;
with Leander.Handles;
with Leander.Sources;

package body Leander is

   function Position_Of
     (Message : String)
      return Source_Position;
   --  The position Message starts with, as "file:line:column: ", or
   --  No_Position.

   --------------
   -- Finalize --
   --------------

   overriding procedure Finalize (This : in out Collection) is
   begin
      if Leander.Errors.Stop_Collecting then
         This.H.Set_Diagnostics (Leander.Errors.Collected);
      end if;
   end Finalize;

   ----------------
   -- Initialize --
   ----------------

   overriding procedure Initialize (This : in out Collection) is
   begin
      Leander.Errors.Start_Collecting (This.H.Echo);
   end Initialize;

   ------------------
   -- Clear_Errors --
   ------------------

   procedure Clear_Errors is
   begin
      Leander.Errors.Clear;
   end Clear_Errors;

   ----------------
   -- Had_Errors --
   ----------------

   function Had_Errors return Boolean
   is (Leander.Errors.Had_Errors);

   function Current_Environment
     (This : Handle'Class)
      return String
   is (This.H.Current_Environment);

   function Get_Slot
     (This : Handle'Class;
      Slot : Slot_Index)
      return Boolean
   is (This.H.Get_Slot (Slot));

   function Get_Slot
     (This : Handle'Class;
      Slot : Slot_Index)
      return String
   is (This.H.Get_Slot (Slot));

   function Get_Slot
     (This : Handle'Class;
      Slot : Slot_Index)
      return Integer
   is (This.H.Get_Slot (Slot));

   function Infer_Type
     (This       : Handle'Class;
      Expression : String)
      return String
   is
      Reports : Collection (This.H);
      pragma Unreferenced (Reports);
   begin
      return This.H.Infer_Type (Expression);
   end Infer_Type;

   function User_Data
     (This : Handle'Class)
      return access User_Data_Interface'Class
   is (This.H.User_Data);

   --------------------
   -- Argument_Modes --
   --------------------

   overriding function Argument_Modes
     (This : Binding_Instance)
      return Skit.Argument_Mode_Array
   is
   begin
      return Modes : constant Skit.Argument_Mode_Array
        (1 .. This.Argument_Count)
        := [others => Skit.Strict];
   end Argument_Modes;

   ----------
   -- Bind --
   ----------

   procedure Bind
     (This           : Handle'Class;
      Name           : String;
      Argument_Types : Foreign_Type_Array;
      Result_Type    : Foreign_Type;
      Eval           : Foreign_Function_Evaluator)
   is
      Res_Types : constant Foreign_Type_Array := [Result_Type];
   begin
      This.Bind (Name, Argument_Types, Res_Types, Eval);
   end Bind;

   ----------
   -- Bind --
   ----------

   procedure Bind
     (This           : Handle'Class;
      Name           : String;
      Argument_Types : Foreign_Type_Array;
      Result_Types   : Foreign_Type_Array;
      Eval           : Foreign_Function_Evaluator)
   is
   begin
      This.H.Bind
        (Name,
         Binding_Instance'
           (Argument_Count => Argument_Types'Length,
            Result_Count   => Result_Types'Length,
            Arg_Types      => Argument_Types,
            Res_Types      => Result_Types,
            Eval           => Eval));
   end Bind;

   ------------------
   -- Cache_Images --
   ------------------

   procedure Cache_Images (This : Handle'Class) is
   begin
      This.H.Cache_Images;
   end Cache_Images;

   -----------
   -- Close --
   -----------

   procedure Close (This : in out Handle'Class) is
      procedure Free is
        new Ada.Unchecked_Deallocation
          (Leander.Handles.Instance'Class,
           Handle_Reference);
   begin
      Free (This.H);
   end Close;

   -------------
   -- Compile --
   -------------

   function Compile
     (This       : Handle'Class;
      Expression : String)
      return String
   is
      Reports : Collection (This.H);
      pragma Unreferenced (Reports);
   begin
      This.H.Compile (Expression);
      return This.H.Pop;
   end Compile;

   ------------
   -- Create --
   ------------

   function Create
     (Size      : Natural := 64 * 1024;
      User_Data : access User_Data_Interface'Class := null)
      return Handle
   is
   begin
      return Handle'
        (H => Handle_Reference (Leander.Handles.Create (Size, User_Data)));
   end Create;

   -----------------
   -- Dump_Module --
   -----------------

   procedure Dump_Module
     (This        : Handle'Class;
      Path        : String;
      Source_Path : String;
      Module_Name : String := "module")
   is
   begin
      This.H.Dump_Module (Path, Source_Path, Module_Name);
   end Dump_Module;

   --------------
   -- Evaluate --
   --------------

   function Evaluate
     (This       : Handle'Class;
      Expression : String)
      return String
   is
      Reports : Collection (This.H);
      pragma Unreferenced (Reports);
   begin
      This.H.Evaluate (Expression);
      return This.H.Pop;
   end Evaluate;

   --------------
   -- Evaluate --
   --------------

   overriding function Evaluate
     (This      : Binding_Instance;
      User_Data : access Skit.User_Data_Interface'Class;
      Arguments : Skit.Object_Array)
      return Skit.Object
   is
      H : constant Handle_Reference := Handle_Reference (User_Data);
   begin
      for I in 1 .. This.Argument_Count loop
         H.Send_Value
           (Slot_Index (I), This.Arg_Types (I), Arguments (I));
      end loop;
      This.Eval (Handle'(H => H));
      return H.Receive_Value (1);
   end Evaluate;

   function Run_Action
     (This      : Handle'Class;
      Statement : String)
      return String;
   --  Statement, an IO action, run: the Prelude's runIO applied to it,
   --  whatever the module has in scope (#222).

   ----------------
   -- Run_Action --
   ----------------

   function Run_Action
     (This      : Handle'Class;
      Statement : String)
      return String
   is
      Reports : Collection (This.H);
      pragma Unreferenced (Reports);
   begin
      This.H.Evaluate (Statement, Run_IO => True);
      return This.H.Pop;
   end Run_Action;

   -------------
   -- Execute --
   -------------

   procedure Execute
     (This      : Handle'Class;
      Statement : String)
   is
      --  The action's result isn't wanted, but it must come off the stack.
      Result : constant String := Run_Action (This, Statement);
      pragma Unreferenced (Result);
   begin
      null;
   end Execute;

   ----------------
   -- Failure_Of --
   ----------------

   function Failure_Of
     (This       : Handle'Class;
      Occurrence : Ada.Exceptions.Exception_Occurrence)
      return Outcome
   is
      use Ada.Exceptions;
      Id      : constant Exception_Id := Exception_Identity (Occurrence);
      Message : constant String := Exception_Message (Occurrence);
      Kind    : constant Failure_Kind :=
                  (if Id = Runtime_Error'Identity
                   then This.H.Last_Failure
                   elsif Id = Compile_Error'Identity
                   then Compile_Failure
                   elsif Id = Skit.Step_Limit_Exceeded'Identity
                   then Step_Limit
                   elsif Id = Skit.Memory_Exhausted'Identity
                   then Out_Of_Memory
                   else Internal_Error);
      Text    : constant String :=
                  (case Kind is
                      when Internal_Error =>
                        Exception_Name (Occurrence)
                        & (if Message = "" then "" else ": " & Message),
                      when Step_Limit =>
                        (if Message = "" then "step limit exceeded"
                         else Message),
                      when Out_Of_Memory =>
                        (if Message = "" then "out of memory"
                         else Message),
                      when others =>
                         Message);
   begin
      return (Succeeded => False,
              Kind      => Kind,
              Message   => Ada.Strings.Unbounded.To_Unbounded_String (Text),
              Position  =>
                (if Kind = Match_Failure then Position_Of (Message)
                 else No_Position));
   end Failure_Of;

   -----------------
   -- Position_Of --
   -----------------

   function Position_Of
     (Message : String)
      return Source_Position
   is
      use Ada.Strings.Fixed;

      function Is_Number (Text : String) return Boolean
      is (Text'Length in 1 .. 9
          and then (for all Ch of Text => Ch in '0' .. '9'));

      Stop : constant Natural := Index (Message, ": ");
   begin
      if Stop = 0 then
         return No_Position;
      end if;

      declare
         Prefix     : String renames Message (Message'First .. Stop - 1);
         Col_Colon  : constant Natural :=
                        Index (Prefix, ":", Ada.Strings.Backward);
         Line_Colon : constant Natural :=
                        (if Col_Colon <= Prefix'First then 0
                         else Index (Prefix (Prefix'First .. Col_Colon - 1),
                                     ":", Ada.Strings.Backward));
      begin
         if Line_Colon <= Prefix'First
           or else not Is_Number (Prefix (Line_Colon + 1 .. Col_Colon - 1))
           or else not Is_Number (Prefix (Col_Colon + 1 .. Prefix'Last))
         then
            return No_Position;
         end if;

         return (File   => Ada.Strings.Unbounded.To_Unbounded_String
                             (Prefix (Prefix'First .. Line_Colon - 1)),
                 Line   => Natural'Value
                             (Prefix (Line_Colon + 1 .. Col_Colon - 1)),
                 Column => Natural'Value
                             (Prefix (Col_Colon + 1 .. Prefix'Last)));
      end;
   end Position_Of;

   -----------------
   -- Load_Module --
   -----------------

   procedure Load_Module
     (This        : Handle'Class;
      Path        : String;
      From_Source : Boolean := False)
   is
      Reports : Collection (This.H);
      pragma Unreferenced (Reports);
   begin
      This.H.Load_Module (Path, From_Source);
   end Load_Module;

   ----------
   -- Load --
   ----------

   function Load
     (This : Handle'Class;
      Path : String)
      return Diagnostic_Array
   is
   begin
      begin
         This.Load_Module (Path);
      exception
         when E : others =>
            This.H.Add_Diagnostic
              ((Position   => No_Position,
                Message    =>
                  Ada.Strings.Unbounded.To_Unbounded_String
                    (Ada.Exceptions.Exception_Name (E) & ": "
                     & Ada.Exceptions.Exception_Message (E)),
                Is_Warning => False));
      end;
      return This.Diagnostics;
   end Load;

   -------------------
   -- Load_Supplied --
   -------------------

   function Load_Supplied
     (This   : Handle'Class;
      Module : String)
      return Diagnostic_Array
   is
   begin
      if not Leander.Sources.Is_Supplied (Module) then
         return
           [1 => (Position   => No_Position,
                  Message    =>
                    Ada.Strings.Unbounded.To_Unbounded_String
                      ("no source is supplied for the module " & Module),
                  Is_Warning => False)];
      end if;
      return This.Load (Leander.Sources.Supplied_Path (Module));
   end Load_Supplied;

   ------------
   -- Supply --
   ------------

   function Supply
     (This   : Handle'Class;
      Text   : String;
      Origin : String)
      return String
   is
      pragma Unreferenced (This);
      Module : constant String := Leander.Sources.Header_Module_Name (Text);
   begin
      if Module /= "" then
         Leander.Sources.Supply (Module, Text, Origin);
      end if;
      return Module;
   end Supply;

   --------------
   -- Withdraw --
   --------------

   procedure Withdraw
     (This   : Handle'Class;
      Module : String)
   is
      pragma Unreferenced (This);
   begin
      Leander.Sources.Withdraw (Module);
   end Withdraw;

   ------------------
   -- Withdraw_All --
   ------------------

   procedure Withdraw_All (This : Handle'Class) is
      pragma Unreferenced (This);
   begin
      Leander.Sources.Withdraw_All;
   end Withdraw_All;

   -----------------
   -- Diagnostics --
   -----------------

   function Diagnostics
     (This : Handle'Class)
      return Diagnostic_Array
   is
      Items : constant Leander.Errors.Diagnostic_Vectors.Vector :=
                This.H.Diagnostics;
   begin
      return Result : Diagnostic_Array (1 .. Natural (Items.Length)) do
         for I in Result'Range loop
            Result (I) := Items (I);
         end loop;
      end return;
   end Diagnostics;

   -----------
   -- Image --
   -----------

   function Image (Item : Diagnostic) return String
   is (Leander.Errors.Image (Item));

   --------------
   -- Set_Echo --
   --------------

   procedure Set_Echo
     (This : Handle'Class;
      Echo : Boolean)
   is
   begin
      This.H.Set_Echo (Echo);
   end Set_Echo;

   ------------
   -- Report --
   ------------

   procedure Report
     (This : Handle'Class)
   is
   begin
      This.H.Report;
   end Report;

   ----------------
   -- Set_Timing --
   ----------------

   procedure Set_Timing
     (This    : Handle'Class;
      Enabled : Boolean)
   is
   begin
      This.H.Set_Timing (Enabled);
   end Set_Timing;

   ----------------------
   -- Set_Minimum_Free --
   ----------------------

   procedure Set_Minimum_Free
     (This    : Handle'Class;
      Percent : Natural)
   is
   begin
      This.H.Set_Minimum_Free (Percent);
   end Set_Minimum_Free;

   --------------------
   -- Set_Step_Limit --
   --------------------

   procedure Set_Step_Limit
     (This  : Handle'Class;
      Steps : Step_Count)
   is
   begin
      This.H.Set_Step_Limit (Skit.Step_Count (Steps));
   end Set_Step_Limit;

   --------------
   -- Set_Slot --
   --------------

   procedure Set_Slot
     (This  : Handle'Class;
      Slot  : Slot_Index;
      Value : Boolean)
   is
   begin
      This.H.Set_Slot (Slot, Value);
   end Set_Slot;

   --------------
   -- Set_Slot --
   --------------

   procedure Set_Slot
     (This  : Handle'Class;
      Slot  : Slot_Index;
      Value : String)
   is
   begin
      This.H.Set_Slot (Slot, Value);
   end Set_Slot;

   --------------
   -- Set_Slot --
   --------------

   procedure Set_Slot
     (This  : Handle'Class;
      Slot  : Slot_Index;
      Value : Integer)
   is
   begin
      This.H.Set_Slot (Slot, Value);
   end Set_Slot;

   -----------------
   -- Steps_Taken --
   -----------------

   function Steps_Taken
     (This : Handle'Class)
      return Step_Count
   is (Step_Count (This.H.Steps_Taken));

   ------------------
   -- Try_Evaluate --
   ------------------

   function Try_Evaluate
     (This       : Handle'Class;
      Expression : String)
      return Outcome
   is
   begin
      return (Succeeded => True,
              Value     => Ada.Strings.Unbounded.To_Unbounded_String
                             (This.Evaluate (Expression)));
   exception
      when E : others =>
         return Failure_Of (This, E);
   end Try_Evaluate;

   -----------------
   -- Try_Execute --
   -----------------

   function Try_Execute
     (This      : Handle'Class;
      Statement : String)
      return Outcome
   is
   begin
      return (Succeeded => True,
              Value     => Ada.Strings.Unbounded.To_Unbounded_String
                             (Run_Action (This, Statement)));
   exception
      when E : others =>
         return Failure_Of (This, E);
   end Try_Execute;

end Leander;
