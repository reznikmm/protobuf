with Ada.Streams.Stream_IO;
with Ada.Wide_Wide_Text_IO;
with League.Strings;
with My_Format.Basics;

procedure Demo is
   use Ada.Streams.Stream_IO;
   use My_Format.Basics;

   File : File_Type;
   Ada_Lovelace : constant Person :=
     (Name       => League.Strings.To_Universal_String ("Ada Lovelace"),
      Birth_Year => 1815);
   Result : Person;
begin
   Create (File, Out_File, "person.my_format");
   Person'Write (Stream (File), Ada_Lovelace);
   Close (File);

   Open (File, In_File, "person.my_format");
   Person'Read (Stream (File), Result);
   Close (File);

   Ada.Wide_Wide_Text_IO.Put_Line
     (Result.Name.To_Wide_Wide_String & "," & Result.Birth_Year'Wide_Wide_Image);
end Demo;
