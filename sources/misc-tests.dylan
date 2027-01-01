Module: lsp-dylan-test-suite

define test test-file-uris ()
  local method check-uri (path :: <string>, uri :: <string>)
          let locator = file-uri-to-locator(uri);
          assert-equal(path, as(<string>, locator));
          assert-equal(uri, locator-to-file-uri(locator));
        end;
  check-uri("/a/b-c_d.dylan", "file:///a/b-c_d.dylan");
  check-uri("/a b/c%d#e?.dylan", "file:///a%20b/c%25d%23e%3F.dylan");
  check-uri("/caf\<c3>\<a9>/", "file:///caf%C3%A9/");
  // Clients may encode characters that we don't, and may use lowercase digits.
  assert-equal("/a:b+c?", as(<string>, file-uri-to-locator("file:///a%3ab%2Bc%3f")));
  assert-instance?(<directory-locator>, file-uri-to-locator("file:///a%20b/"));
  assert-signals(<error>, file-uri-to-locator("file:///a%2"));
  assert-signals(<error>, file-uri-to-locator("file:///a%zz"));
end test;

// https://github.com/dylan-lang/lsp-dylan/issues/27
define test test-symbol-at-position ()
  local method check-symbol (want, line :: <string>, column :: <integer>)
          let doc = make(<open-document>, uri: "file:///a.dylan", lines: vector(line));
          assert-equal(want, symbol-at-position(doc, 0, column),
                       format-to-string("symbol in %= at column %d", line, column));
        end;
  // At the start, in the middle, and at the end of the name.
  check-symbol("foo-bar?", "if (foo-bar?(x))", 4);
  check-symbol("foo-bar?", "if (foo-bar?(x))", 7);
  check-symbol("foo-bar?", "if (foo-bar?(x))", 12);
  // On the tilde, just after it, and in the middle of the name.
  check-symbol("foo-bar?", "if (~foo-bar?(x))", 4);
  check-symbol("foo-bar?", "if (~foo-bar?(x))", 5);
  check-symbol("foo-bar?", "if (~foo-bar?(x))", 8);
  // Other characters that can't start a name.
  check-symbol("x", "-x", 1);
  check-symbol("name", "?name:name", 1);
  check-symbol("rest", "??rest", 2);
  // Characters that can start a name.
  check-symbol("*debug?*", "~*debug?*", 3);
  check-symbol("<foo>", "<foo>", 1);
  check-symbol("$a=b/c~d", "$a=b/c~d", 1);
  // Operators
  check-symbol("~", "~ foo", 0);
  check-symbol("~==", "a ~== b", 3);
  check-symbol("-", "a - b", 2);
  check-symbol("=>", "a => b", 2);
  // No name
  check-symbol(#f, "a  b", 2);
  check-symbol(#f, "", 0);
  check-symbol(#f, "a", 2);
end test;
