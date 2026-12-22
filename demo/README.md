# Ada Protobuf examples

Run the examples from the repository root. Install Alire, GNAT, GPRbuild
and the Protocol Buffers compiler (`protoc`). Make sure `protoc` is on
your PATH. Both examples pin the Ada plugin to this checkout.

| Example | What it demonstrates | Command |
| --- | --- | --- |
| [01_basic](01_basic/) | Generate one Ada package and round-trip a person through a binary file | `alr -C demo/01_basic run` |
| [02_dependencies](02_dependencies/) | Import another schema and rebuild only affected packages with GNU Make 4.3+ | `alr -C demo/02_dependencies run` |

Each directory is an independent Alire project. The examples use the same
Ada package names, so build them separately. Edit the schemas and the
handwritten Ada sources. The build generates the child packages in `src/`.
