# 01 · A single schema

Run from this directory with Alire and `protoc` on your PATH.

```sh
alr run
```

The Alire pre-build action runs `protoc --ada_out=src basics.proto` on
each build. The schema's package name and file name give the Ada child
package `My_Format.Basics`. The handwritten [parent package](src/my_format.ads)
provides `My_Format`.

[The program](src/demo.adb) writes a `Person` to `person.my_format` with
`Person'Write`, reads it back with `Person'Read` and prints the decoded fields.

```text
Ada Lovelace, 1815
```

To inspect the same file with the standard protobuf compiler, run

```sh
protoc --decode=My_Format.Person basics.proto < person.my_format
```
