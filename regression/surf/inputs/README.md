# Input files of the surf regression tests

One file, read by `../source/pegasus-regions.lisp`.

## pegasus-subtracted-resaved.iwp

A solid of 192 faces in two filled regions, in the native file format of
the smlib system's geometry kernel.

- **Origin.**  A solid produced from public test data of the European
  PEGASUS project.  How the solid was produced from that data is not
  recorded; its name says a subtraction.
- **This copy.**  The solid was read from an older native file and saved
  again with the kernel this repository builds (SMLib 10 from NVIDIA's
  open-source usd-brep, release 1.0.1), by the kernel's own
  `SmBrepData::ReadPartFromFile` and `WritePartToFile`, with nothing done
  to it in between.  The older file is healed by the kernel each time it
  is read, and in that release the healer's result depends on the
  allocator; a file the kernel saved is read as it stands.  The test's
  comment says more.
- 2,564,733 bytes; sha256
  `2ddbf8ce733d8d0f5f1923336f9fe731abebc71faeb641749b04a6f40e2eca0c`.
