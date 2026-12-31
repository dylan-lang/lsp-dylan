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
