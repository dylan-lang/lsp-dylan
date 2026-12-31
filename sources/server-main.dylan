Module: dylan-lsp-server

define command-line <lsp-server-command-line> ()
  option debug-server? :: <boolean> = #f,
    names: #("debug-server"),
    kind: <flag-option>,
    help: "Turn on debugging for the LSP server. [%default%]";
  option debug-opendylan? :: <boolean> = #f,
    names: #("debug-opendylan"),
    kind: <flag-option>,
    help: "Turn on debugging for Open Dylan. [%default%]";
  option build-dependents? :: <boolean> = #t,
    names: #("build-dependents"),
    negative-names: #("no-build-dependents"),
    kind: <flag-option>,
    help: "When a file is saved, build the libraries that use its library, as well as"
      " the library itself. Use --no-build-dependents to turn this off. [%default%]";
  option log-file :: <file-locator>,
    names: #("log"),
    variable: "FILE",
    kind: <parameter-option>,
    default: as(<file-locator>, "dylan-lsp-server.log"),
    help: "Server log file. [%default%]";
end command-line;

define function main
    (name :: <string>, arguments :: <vector>)
  let command = make(<lsp-server-command-line>, help: "Dylan LSP server");
  block ()
    parse-command-line(command, application-arguments());

    // Log to stderr so it shows up in the *lsp-dylan::stderr* buffer.  Log to
    // a rolling temp file so we have a history and because I've seen the Emacs
    // LSP client's *lsp-dylan::stderr* buffer not be kept up to date when the
    // process restarts.
    let file-target = make(<rolling-file-log-target>,
                           pathname: command.log-file);
    *log* := make(<log>,
                  name: "lsp",
                  level: $debug-level,
                  targets: list($stderr-log-target, file-target));

    lsp-server-top-level(debug-server?: command.debug-server?,
                         debug-opendylan?: command.debug-opendylan?,
                         build-dependents?: command.build-dependents?);
  exception (err :: <abort-command-error>)
    format-out("Error: %s\n", err);
    force-out();
    exit-application(exit-status(err));
  end;
end function;

main(application-name(), application-arguments());
