with Ada.Streams; use Ada.Streams;
with Ada.Text_IO; use Ada.Text_IO;
with Interfaces; use Interfaces;
with PB_Support.Memory_Streams;
with Zigzag.Test; use Zigzag.Test;

procedure Main is
   package I32 is new Integer_IO (Integer_32);
   package I64 is new Integer_IO (Integer_64);

   function Hex (Text : String) return Stream_Element_Array is
      Data : Stream_Element_Array (1 .. Text'Length / 2);
      Last : Stream_Element_Offset := 0;
      J    : Positive := Text'First;
   begin
      while J <= Text'Last loop
         if Text (J) = ' ' then
            J := J + 1;
         else
            Last := Last + 1;
            Data (Last) := Stream_Element'Value
              ("16#" & Text (J .. J + 1) & "#");
            J := J + 2;
         end if;
      end loop;
      return Data (1 .. Last);
   end Hex;

   procedure Check (Line : String) is
      Input, Output : aliased PB_Support.Memory_Streams.Memory_Stream;
      Expected, Actual : Sample;
      Last : Positive;
   begin
      I32.Get (Line, Expected.Small, Last);
      I64.Get (Line (Last + 1 .. Line'Last), Expected.Large, Last);
      Expected.Packed_Small.Append (Expected.Small);
      Expected.Packed_Large.Append (Expected.Large);

      declare
         Bytes : constant Stream_Element_Array := Hex (Line (Last + 1 .. Line'Last));
      begin
         Input.Write (Bytes);
         Sample'Read (Input'Access, Actual);
         if Actual.Small /= Expected.Small or else Actual.Large /= Expected.Large
           or else Actual.Packed_Small.Length /= 1
           or else Actual.Packed_Large.Length /= 1
           or else Actual.Packed_Small.Get (1) /= Expected.Small
           or else Actual.Packed_Large.Get (1) /= Expected.Large
         then
            raise Program_Error with "Decode failed for " & Line;
         end if;

         Sample'Write (Output'Access, Expected);
         if Output.Data.To_Stream_Element_Array /= Bytes then
            raise Program_Error with "Encode failed for " & Line;
         end if;
      end;
   end Check;

   File : File_Type;
begin
   Open (File, In_File, "vectors.hex");
   while not End_Of_File (File) loop
      declare
         Line : constant String := Get_Line (File);
      begin
         if Line /= "" and then Line (1) /= '#' then
            Check (Line);
         end if;
      end;
   end loop;
   Close (File);
end Main;
