Module: lsp-dylan-test-suite

define function used-libraries (name :: <string>, contents :: <string>)
 => (names :: false-or(<sequence>))
  let names = file-used-libraries(write-test-file(name, contents: contents));
  names & as(<list>, names)
end function;

define test test-file-used-libraries ()
  assert-equal(#("common-dylan", "io", "strings"),
               used-libraries("typical.dylan",
                              #r"""
                              Module: dylan-user
                              Synopsis: use nothing;

                              // use comment;
                              define library typical
                                use Common-Dylan;
                                use io,
                                  import: { format, streams },
                                  rename: { use => \use };
                                /* use another-comment; */
                                use strings, export: all;
                                export typical, use, not-this;
                              end library typical;

                              define module typical
                                use not-a-library;
                              end module;
                              """));
  assert-equal(#("a", "b"),
               used-libraries("after-module.dylan",
                              """
                              module: Dylan-User

                              define module m
                                use not-a-library;
                              end;

                              define library after-module use a; use b end;
                              """));
  assert-equal(#("a"),
               used-libraries("after-syntax-error.dylan",
                              """
                              Module: dylan-user

                              define module m
                                use ) not-a-library;
                              end;

                              define library after-syntax-error
                                use a;
                              end;
                              """));
  // A library named "use", and one that uses a library named "use".
  assert-equal(#("use"),
               used-libraries("named-use.dylan",
                              "Module: dylan-user\n\ndefine library use use use; end;\n"));
  assert-equal(#(),
               used-libraries("empty.dylan",
                              "Module: dylan-user\n\ndefine library empty end;\n"));
  assert-false(used-libraries("no-library.dylan",
                              "Module: dylan-user\n\ndefine module m use a; end;\n"));
  assert-false(used-libraries("incomplete.dylan",
                              "Module: dylan-user\n\ndefine library incomplete use a;\n"));
  assert-false(used-libraries("other-module.dylan",
                              "Module: other\n\ndefine library l use a; end;\n"));
end test;

// Make a library, in a workspace, that uses the given libraries.
define function write-test-library
    (directory :: <string>, name :: <string>, #rest used-libraries) => ()
  let path = concatenate(directory, "/", name);
  write-test-file(concatenate("dependents-ws/", path, ".lid"),
                  contents: format-to-string("Library: %s\nFiles: %s\n", name, name));
  let clauses = map(curry(format-to-string, "  use %s;\n"), used-libraries);
  write-test-file(concatenate("dependents-ws/", path, ".dylan"),
                  contents: format-to-string("Module: dylan-user\n\n"
                                               "define library %s\n%send library;\n",
                                             name, join(clauses, "")));
  write-test-file(concatenate("dependents-ws/registry/generic/", name),
                  contents: format-to-string("abstract://dylan/%s.lid\n", path));
end function;

define test test-find-dependents ()
  write-test-file("dependents-ws/dylan-package.json",
                  contents: """
                    {
                      "name": "base",
                      "version": "0.1.0",
                      "description": "x",
                      "url": "x",
                      "dependencies": []
                    }
                    """);
  write-test-file("dependents-ws/workspace.json", contents: "{}");
  // The names are chosen so that alphabetical order isn't a correct build order.
  write-test-library("src", "base", "common-dylan");
  write-test-library("src", "z-direct", "common-dylan", "Base");
  write-test-library("src", "a-indirect", "z-direct", "m-direct");
  write-test-library("src", "m-direct", "base", "z-direct");
  write-test-library("src", "unrelated", "common-dylan");
  // Installed packages are outside the workspace so they aren't read, and therefore a
  // library that only uses "base" by way of one isn't found.
  write-test-library("src", "via-package", "package");
  write-test-library("src", "cycle-1", "cycle-2");
  write-test-library("src", "cycle-2", "cycle-1");
  write-test-library("_packages/package/current/src", "package", "base");
  // The first source file of this one doesn't exist.
  write-test-file("dependents-ws/src/incomplete.lid",
                  contents: "Library: incomplete\nFiles: missing\n       incomplete\n");
  write-test-file("dependents-ws/src/incomplete.dylan",
                  contents: "Module: dylan-user\n\n"
                    "define library incomplete\n  use unrelated;\nend;\n");
  write-test-file("dependents-ws/registry/generic/incomplete",
                  contents: "abstract://dylan/src/incomplete.lid\n");
  // The LID file doesn't exist.
  write-test-file("dependents-ws/registry/generic/missing",
                  contents: "abstract://dylan/missing.lid\n");
  let directory = subdirectory-locator(test-temp-directory(), "dependents-ws");
  let workspace = ws/load-workspace(directory: directory);
  local method dependents (name)
          as(<list>, find-dependents(workspace, name))
        end;
  assert-equal(#("z-direct", "m-direct", "a-indirect"), dependents("base"));
  assert-equal(#("m-direct", "a-indirect"), dependents("z-direct"));
  assert-equal(#("via-package"), dependents("package"));
  assert-equal(#(), dependents("a-indirect"));
  assert-equal(#("incomplete"), dependents("unrelated"));
end test;
