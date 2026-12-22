with Ada.Streams.Stream_IO;
with Ada.Wide_Wide_Text_IO;
with League.Strings;
with My_Format.Basics;
with My_Format.Departments;

procedure Demo is
   use Ada.Streams.Stream_IO;
   use League.Strings;
   use My_Format.Basics;
   use My_Format.Departments;

   File   : File_Type;
   Team   : Department;
   Result : Department;
begin
   Team.Name := To_Universal_String ("Engineering");
   Team.Manager :=
     (Is_Set => True,
      Value  => (Name       => To_Universal_String ("Ada"),
                 Birth_Year => 1815,
                 Gender     => (Is_Set => True, Value => Female)));
   Team.Employees.Individual.Append (Team.Manager.Value);
   Team.Employees.Individual.Append
     ((Name       => To_Universal_String ("Salvador"),
       Birth_Year => 1904,
       Gender     => (Is_Set => True, Value => Male)));
   Team.Employees.Useless_Symbol := 666;

   Create (File, Out_File, "department.my_format");
   Department'Write (Stream (File), Team);
   Close (File);

   Open (File, In_File, "department.my_format");
   Department'Read (Stream (File), Result);
   Close (File);

   Ada.Wide_Wide_Text_IO.Put_Line (Result.Name.To_Wide_Wide_String);
   if Result.Manager.Is_Set then
      Ada.Wide_Wide_Text_IO.Put_Line
        ("Manager: " & Result.Manager.Value.Name.To_Wide_Wide_String);
   end if;
   for J in 1 .. Length (Result.Employees.Individual) loop
      Ada.Wide_Wide_Text_IO.Put_Line
        ("- " & Result.Employees.Individual (J).Name.To_Wide_Wide_String);
   end loop;
end Demo;
