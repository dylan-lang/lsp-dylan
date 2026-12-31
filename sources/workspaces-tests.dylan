Module: lsp-dylan-test-suite

// Make a workspace with these libraries, none of which have dependencies:
//   abc             - includes common.lid, which has no "Library" header
//   abc-test-suite  - the default library
//   abc-tool        - in a subdirectory
define function make-test-workspace () => (directory :: <directory-locator>)
  write-test-file("ws/dylan-package.json",
                  contents: """
                    {
                      "name": "abc",
                      "version": "0.1.0",
                      "description": "x",
                      "url": "x",
                      "dependencies": []
                    }
                    """);
  write-test-file("ws/workspace.json",
                  contents: """
                    { "default-library": "Abc-Test-Suite" }
                    """);
  write-test-file("ws/sources/common.lid",
                  contents: "Files: common\n");
  write-test-file("ws/sources/abc.lid",
                  contents: "Library: abc\nFiles: library\n       lib/abc.dylan\n"
                    "       shared\nLID: common.lid\n");
  write-test-file("ws/sources/test-suite.lid",
                  contents: "Library: abc-test-suite\nFiles: tests\n       shared\n");
  write-test-file("ws/tool/tool.lid",
                  contents: "Library: abc-tool\nFiles: library.dylan\n"
                    "       ../sources/lib/abc.dylan\n");
  // One absolute path, as written by `deft update`, and two relative ones.
  let directory = subdirectory-locator(test-temp-directory(), "ws");
  write-test-file(format-to-string("ws/registry/%s/abc", as(<string>, $platform-name)),
                  contents: concatenate(as(<string>, directory), "sources/abc.lid\n"));
  write-test-file("ws/registry/generic/abc-test-suite",
                  contents: "abstract://dylan/sources/test-suite.lid\n");
  // Library names, and therefore registry file names, aren't case sensitive.
  write-test-file("ws/registry/generic/ABC-Tool",
                  contents: "abstract://dylan/tool/tool.lid\n");
  // Platform-specific entries take precedence, so this one shouldn't be used.
  write-test-file("ws/registry/generic/abc",
                  contents: "abstract://dylan/tool/tool.lid\n");
  // The LID file doesn't exist.
  write-test-file("ws/registry/generic/missing",
                  contents: "abstract://dylan/missing.lid\n");
  directory
end function;

define test test-find-library-containing-file ()
  let directory = make-test-workspace();
  let workspace = ws/load-workspace(directory: directory);
  local method find-library (path :: <string>)
          find-library-containing-file
            (workspace, merge-locators(as(<file-locator>, path), directory))
        end;
  // Not the default library.
  assert-equal("abc", find-library("sources/library.dylan"));
  // Same file name in a different directory.
  assert-equal("abc-tool", find-library("tool/library.dylan"));
  assert-equal("abc-test-suite", find-library("sources/tests.dylan"));
  // Listed in an included LID file.
  assert-equal("abc", find-library("sources/common.dylan"));
  // In two libraries, one of which is the default library.
  assert-equal("abc-test-suite", find-library("sources/shared.dylan"));
  // In two libraries, neither of which is the default library.
  assert-equal("abc", find-library("sources/lib/abc.dylan"));
  // Not in any library.
  assert-false(find-library("sources/unknown.dylan"));
end test;
