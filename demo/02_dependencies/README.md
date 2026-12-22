# 02 · Imported schemas and incremental generation

Run from this directory with Alire, `protoc` and GNU Make 4.3 or later
on your PATH.

```sh
alr run
```

[departments.proto](proto/departments.proto) imports [basics.proto](proto/basics.proto).
A department has an optional manager of type `Person` and a required
`Crowd` of employees. [The program](src/demo.adb) writes a department to
`department.my_format`, reads it back and prints

```text
Engineering
Manager: Ada
- Ada
- Salvador
```

## Try incremental generation

Alire runs [Make](Makefile) before building Ada. Each invocation of
`protoc` produces a specification, a body and a Make dependency file
via `--dependency_out`. The grouped target rule (`&:`) handles all three
outputs together. Inspect `src/departments.d` to see both input schemas.

After the first build, watch which `protoc` commands run.

```sh
alr build                         # No schema changes
touch proto/departments.proto
alr build                         # Only departments.proto
touch proto/basics.proto
alr build                         # Both schemas
```

Both schemas declare `package My_Format` and contain messages. The Makefile
therefore expects `src/my_format-<name>.ads` and `.adb` for each schema.
Adjust `PARENT_PKG` if you rename the package. An enum-only schema may
generate just a specification and would need a different rule.

Use `make clean` to remove generated Ada and dependency files. The next
`alr build` regenerates them.
