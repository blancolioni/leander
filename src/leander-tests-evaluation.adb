with Ada.Exceptions;
with Ada.Strings.Unbounded;
with Ada.Text_IO;

package body Leander.Tests.Evaluation is

   procedure Test
     (Expression     : String;
      Expected_Type  : String;
      Expected_Value : String;
      Handle         : Leander.Handle;
      Action         : Boolean := False);
   --  With Action, Expression is an IO action, and it is run as the driver
   --  runs a program's main: the Prelude does not export runIO (#256).

   ---------------
   -- Run_Tests --
   ---------------

   procedure Run_Tests is
      Handle : Leander.Handle :=
                 Leander.Create (256 * 1024);
   begin
      Test ("1", "Num a => a", "1", Handle);
      Test ("null []", "Bool", "K", Handle);
      Test ("null [1]", "Bool", "K I", Handle);
      Test ("length []", "Int", "0", Handle);
      Test ("length [1]", "Int", "1", Handle);
      Test ("length [1,2,3,4]", "Int", "4", Handle);
      Test ("zero 0", "Bool", "K", Handle);
      Test ("zero 1", "Bool", "K I", Handle);
      Test ("zero 100", "Bool", "K I", Handle);
      Test ("small 3", "Bool", "K", Handle);
      Test ("small 5", "Bool", "K I", Handle);
      Test ("id 123", "Num a => a", "123", Handle);
      Test ("const 3 []", "Num a => a", "3", Handle);
      Test ("2 * 3 + 4", "Num a => a", "10", Handle);
      Test ("2 + 3 * 4", "Num a => a", "14", Handle);
      Test ("2 - 3 * 4", "Num a => a", "-10", Handle);
      Test ("seq (#trace 42) 4", "Num a => a", "4", Handle);
      Test ("sum [1,2,3,4]", "Num a => a", "10", Handle);
      Test ("sum (map (+1) [1,2,3])", "Num a => a", "9", Handle);
      Test ("length (take 10 [1,2,3])", "Int", "3", Handle);
      Test ("length (take 2 [1,2,3])", "Int", "2", Handle);
      --  Test ("sum (do { x <- [42]; return x })", "Int", "42", Env, Prelude);
      --  Test ("sum (do { let x = 42; return x })", "Int", "42", Env, Prelude);
      Test ("maybe 42 id Nothing", "Num a => a", "42", Handle);
      Test ("maybe 0 sum (Just [1,2,3])", "Num a => a", "6", Handle);
      Test ("fst (123,456)", "Num a => a", "123", Handle);
      Test ("snd (123,456)", "Num a => a", "456", Handle);
      Test ("(*2) 3", "Num a => a", "6", Handle);
      Test ("length ""Hello""", "Int", "5", Handle);
      Test ("putChar 'A'", "IO ()", "I", Handle, Action => True);
      Test ("putStr ""Hello, world!\n""", "IO ()", "I", Handle,
            Action => True);

      --  Doubles (#85)
      Test ("1.5", "Double", "1.5", Handle);
      Test ("3.7 + 1", "Double", "4.7", Handle);
      Test ("1 / 0.0", "Double", "Infinity", Handle);
      Test ("0.0 / 0", "Double", "NaN", Handle);
      Test ("fromIntegral (length [1,2,3]) / 2.0", "Double", "1.5", Handle);
      Test ("1 / 2", "Fractional a => a", "0.5", Handle);
      Test ("sqrt 2.25", "Double", "1.5", Handle);

      --  Expression signatures (#196).
      Test ("1 :: Int", "Int", "1", Handle);
      Test ("(1 :: Num a => a) + 2", "Num a => a", "3", Handle);
      Test ("read ""42"" :: Int", "Int", "42", Handle);
      Test ("(read ""7"" :: Int) + 1", "Int", "8", Handle);
      Test ("head ([3] :: [Int])", "Int", "3", Handle);
      Test ("length ([] :: [Int])", "Int", "0", Handle);
      Test ("fst (1 :: Int, True :: Bool)", "Int", "1", Handle);
      Test ("head [1 :: Int, 2]", "Int", "1", Handle);
      Test ("(\x -> x :: Int) 3", "Int", "3", Handle);
      Test ("if True then 1 :: Int else 2", "Int", "1", Handle);
      Test ("let { f = id :: a -> a } in f True", "Bool", "K", Handle);
      Test ("(map :: (a -> b) -> [a] -> [b]) (+ 1) [1] == [2]",
            "Bool", "K", Handle);

      Handle.Report;
      Handle.Close;
   end Run_Tests;

   ----------
   -- Test --
   ----------

   procedure Test
     (Expression     : String;
      Expected_Type  : String;
      Expected_Value : String;
      Handle         : Leander.Handle;
      Action         : Boolean := False)
   is
   begin
      declare
         Inferred_Type : constant String := Handle.Infer_Type (Expression);
      begin
         if Inferred_Type /= Expected_Type then
            Fail (Expression, Expected_Type, Inferred_Type);
         elsif Action then
            declare
               use Ada.Strings.Unbounded;
               Result : constant Leander.Outcome :=
                          Handle.Try_Execute (Expression);
            begin
               if Result.Succeeded then
                  Test (Expression, Expected_Value, To_String (Result.Value));
               else
                  Fail (Expression, Expected_Value,
                        To_String (Result.Message));
               end if;
            end;
         else
            declare
               Value : constant String := Handle.Evaluate (Expression);
            begin
               Test (Expression, Expected_Value, Value);
            end;
         end if;
      end;
   exception
      when E : others =>
         Error (Expression, Ada.Exceptions.Exception_Message (E));
         Ada.Text_IO.Put_Line
           (Ada.Text_IO.Standard_Error,
            Ada.Exceptions.Exception_Information (E));
   end Test;

end Leander.Tests.Evaluation;
