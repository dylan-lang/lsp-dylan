Module: lsp-dylan-impl
Synopsis: Global options, and conversion between URIs and locators


// Server started with --debug-server command line option? If true, let the server
// crash and display a backtrace in the LSP stderr buffer instead of logging
// the error.
define variable *debug-mode?* :: <boolean> = #f;

// LSP client asked to trace messages?
define variable *trace-messages?* :: <boolean> = #f;

// LSP client asked to trace in more detail? (Unused as of Mar 2024.)
define variable *trace-verbose?* :: <boolean> = #f;

// When a file is saved, also build the libraries that use the library that contains it?
define variable *build-dependents?* :: <boolean> = #t;

define function ensure-trailing-slash
    (s :: <string>) => (s-slash :: <string>)
  if (ends-with?(s, "/"))
    s
  else
    concatenate(s, "/")
  end
end function;

// Turn a URL string received from the client into a file or directory locator,
// depending on whether it ends in a '/' character. Signals an error if the URL is invalid.
define function file-uri-to-locator
    (url :: <string>) => (loc :: <locator>)
  assert(starts-with?(url, "file://"));
  let stripped = percent-decode(copy-sequence(url, start: size("file://")));
  if (ends-with?(stripped, "/"))
    as(<directory-locator>, stripped)
  else
    as(<file-locator>, stripped)
  end
end function;

// Turn a locator into a file URL string for sending back to the client.
define function locator-to-file-uri
    (loc :: <locator>) => (uri :: <string>)
  concatenate("file://", percent-encode(as(<string>, loc)))
end function;

// Characters other than letters and digits that don't need to be encoded in the path of a
// URI. See https://www.rfc-editor.org/rfc/rfc3986#section-3.3
define constant $uri-path-punctuation = "/-._~!$&'()*+,;=:@";

// Replace each byte of `path` that isn't allowed in the path of a URI with "%XX". For
// characters that aren't ASCII this encodes each byte of the UTF-8 encoding, as it should.
define function percent-encode
    (path :: <string>) => (encoded :: <string>)
  with-output-to-string (stream)
    for (char in path)
      if (ascii-alphanumeric?(char) | member?(char, $uri-path-punctuation))
        write-element(stream, char);
      else
        format(stream, "%%%s",
               integer-to-string(as(<integer>, char), base: 16, size: 2));
      end;
    end;
  end
end function;

// Replace each "%XX" in `string` with the byte that it represents.
define function percent-decode
    (string :: <string>) => (decoded :: <string>)
  with-output-to-string (stream)
    iterate loop (start = 0)
      let percent = position(string, '%', start: start) | string.size;
      write(stream, string, start: start, end: percent);
      if (percent < string.size)
        let next = percent + 3;
        if (next > string.size
              | ~every?(hexadecimal-digit?, copy-sequence(string, start: percent + 1, end: next)))
          error("invalid percent-encoding in URI: %s", string);
        end;
        write-element(stream,
                      as(<character>,
                         string-to-integer(string, base: 16, start: percent + 1, end: next)));
        loop(next);
      end;
    end;
  end
end function;

define function ascii-alphanumeric?
    (char :: <character>) => (alphanumeric? :: <boolean>)
  ('a' <= char & char <= 'z') | ('A' <= char & char <= 'Z') | ('0' <= char & char <= '9')
end function;
