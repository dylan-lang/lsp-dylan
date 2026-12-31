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
// depending on whether it ends in a '/' character.
define function file-uri-to-locator
    (url :: <string>) => (loc :: <locator>)
  assert(starts-with?(url, "file://"));
  let stripped = copy-sequence(url, start: size("file://"));
  if (ends-with?(stripped, "/"))
    as(<directory-locator>, stripped)
  else
    as(<file-locator>, stripped)
  end
end function;

// Turn a locator into a file URL string for sending back to the client.
define function locator-to-file-uri
    (loc :: <locator>) => (uri :: <string>)
  concatenate("file://", as(<string>, loc))
end function;
