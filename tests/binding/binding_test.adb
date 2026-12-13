--  A host built against the packages leander --ada-binding writes (ADR
--  0004, section 5), which CI generates, compiles with Leander's own
--  warnings and style checks, and runs: Trellis_Host_Binding from the
--  specification TrellisHost, and Script_Binding from the fixed program
--  Script, which calls through both.

with Ada.Command_Line;
with Ada.Strings.Unbounded;
with Ada.Text_IO;

with Leander.Calls;

with Script_Binding;
with Trellis_Host_Binding;

procedure Binding_Test is

   package Host renames Trellis_Host_Binding;
   package Fixed renames Script_Binding;

   use Ada.Strings.Unbounded;

   Script : constant String := "share/leander/tests/bindings/Script.hs";

   Checks   : Natural := 0;
   Failures : Natural := 0;

   procedure Check (Name : String; Pass : Boolean);

   function Image (Places : Host.Place_Array) return String;
   function Image (Places : Fixed.Full_Result_Array) return String;

   -----------
   -- Check --
   -----------

   procedure Check (Name : String; Pass : Boolean) is
   begin
      Checks := Checks + 1;
      if not Pass then
         Failures := Failures + 1;
         Ada.Text_IO.Put_Line ("FAILED: " & Name);
      end if;
   end Check;

   -----------
   -- Image --
   -----------

   function Image (Places : Host.Place_Array) return String is
      Result : Unbounded_String;
   begin
      for P of Places loop
         Append (Result,
                 P.F1'Image & P.F2'Image & P.F3'Image & P.F4'Image
                 & P.F5'Image & ";");
      end loop;
      return To_String (Result);
   end Image;

   -----------
   -- Image --
   -----------

   function Image (Places : Fixed.Full_Result_Array) return String is
      Result : Unbounded_String;
   begin
      for P of Places loop
         Append (Result,
                 P.F1'Image & P.F2'Image & P.F3'Image & P.F4'Image
                 & P.F5'Image & ";");
      end loop;
      return To_String (Result);
   end Image;

   Handle : Leander.Handle := Leander.Create (256 * 1024);

   Tall_Image : constant String :=
                  " 1 0 24 512 744; 2 512 24 512 372; 3 512 396 512 372;";

begin
   if Leander.Has_Errors (Handle.Load (Script)) then
      Ada.Text_IO.Put_Line ("FAILED: " & Script & " did not compile");
      Ada.Command_Line.Set_Exit_Status (Ada.Command_Line.Failure);
      return;
   end if;

   --  Through the specification's binding: exports found by name, and
   --  checked by type.

   declare
      Layouts : constant Host.Name_Array := Host.Layout_Names (Handle);
      Tall    : constant Host.Layout := Host.Find_Layout (Handle, "tall");
      Places  : constant Host.Place_Array :=
                  Host.Call (Handle, Tall, 0, 24, 1024, 744, 3);
      Shifted : constant Host.Place_Array :=
                  Host.Call (Handle, Host.Find_Shift (Handle, "shift"),
                             Places, 10);
      Labels  : constant Host.String_Array :=
                  Host.Call (Handle, Host.Find_Labels (Handle, "labels"), 3);
      Said    : constant Host.Describe_Result :=
                  Host.Call (Handle,
                             Host.Find_Describe (Handle, "describe"),
                             "abc", 1);
   begin
      Check ("two layouts", Layouts'Length = 2);
      Check ("tall", Image (Places) = Tall_Image);
      Check ("shift",
             Image (Shifted)
             = " 1 10 24 512 744; 2 522 24 512 372; 3 522 396 512 372;");
      Check ("no places",
             Host.Call (Handle, Tall, 0, 0, 10, 10, 0)'Length = 0);
      Check ("labels",
             Labels'Length = 3
             and then To_String (Labels (1)) = "w1"
             and then To_String (Labels (3)) = "w3");
      Check ("describe",
             To_String (Said.F1) = "abc!" and then Said.F2
             and then Said.F3 = '+');
      Check ("total",
             Host.Call (Handle, Host.Find_Total (Handle, "total"),
                        [1, 2, 3, 4]) = 10);
      Check ("total of none",
             Host.Call (Handle, Host.Find_Total (Handle, "total"),
                        Host.Integer_Array'(1 .. 0 => 0)) = 0);
      Host.Call (Handle, Host.Find_OnKey (Handle, "keys"), 10, 0);
      Check ("keys", True);
      Host.Call (Handle, Host.Find_Start (Handle, "start"));
      Check ("start", True);
   end;

   declare
      Wrong : Host.Layout;
      pragma Unreferenced (Wrong);
   begin
      Wrong := Host.Find_Layout (Handle, "describe");
      Check ("a layout of the wrong type", False);
   exception
      when Leander.Calls.Export_Error =>
         Check ("a layout of the wrong type", True);
   end;

   --  Through the fixed program's binding: each export is its own kind,
   --  found by its own name.

   declare
      Places : constant Fixed.Full_Result_Array :=
                 Fixed.Call (Handle, Fixed.Find_Tall (Handle),
                             0, 24, 1024, 744, 3);
   begin
      Check ("fixed tall", Image (Places) = Tall_Image);
      Check ("fixed total",
             Fixed.Call (Handle, Fixed.Find_Total (Handle), [5, 6]) = 11);
   end;

   Handle.Close;

   Ada.Text_IO.Put_Line
     ("binding test:" & Checks'Image & " checks," & Failures'Image
      & " failed");
   if Failures > 0 then
      Ada.Command_Line.Set_Exit_Status (Ada.Command_Line.Failure);
   end if;
end Binding_Test;
