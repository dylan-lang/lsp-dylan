Module: lsp-dylan-impl
Synopsis: Build projects and send the compiler's warnings to the client


// Build all libraries in the workspace that use the library named `name`, which contains
// `file`, either directly or indirectly.
define function build-dependents
    (session :: <session>, file :: <file-locator>, name :: <string>) => ()
  let workspace = ws/load-workspace(directory: file.locator-directory);
  let dependents = find-dependents(workspace, name);
  log-debug("build-dependents: Libraries that use %s: %s", name, join(dependents, ", "));
  for (dependent in dependents)
    let project = ensure-library-open(file, dependent);
    if (project)
      build-and-publish-diagnostics(session, project, dependent);
    else
      show-error(session, "Couldn't open project %=, which uses %s, so it was not"
                   " compiled. Try running `deft update` and `deft build -a`.",
                 dependent, name);
    end;
    flush(session);
  end;
end function;

// Build `project`, the project for the library named `name`, and tell the client the result.
define function build-and-publish-diagnostics
    (session :: <session>, project :: od/<project-object>, name :: <string>) => ()
  let warnings = build-open-project(project);
  log-debug("build-and-publish-diagnostics: done building %=", project);
  show-info(session, "Build of %s complete, %s warning%s",
            name,
            if (empty?(warnings)) "no" else warnings.size end,
            if (warnings.size == 1) "" else "s" end);
  publish-diagnostics(session, project, warnings);
end function;

// Maps the URI of each file that currently has diagnostics in the client to the project
// whose build reported them.
define constant $diagnostics-projects :: <string-table> = make(<string-table>);

// Send the client the warnings from a build of `project`, and clear diagnostics from
// previous builds that no longer apply.
// https://microsoft.github.io/language-server-protocol/specifications/specification-3-15/#textDocument_publishDiagnostics
// https://microsoft.github.io/language-server-protocol/specifications/specification-3-15/#diagnostic
define function publish-diagnostics
     (session :: <session>, project :: od/<project-object>, warnings :: <sequence>) => ()
  // Since textDocument/publishDiagnostics has a uri parameter it seems we have
  // to send warnings separately for each file that has them.
  local
    method source-uri (loc)
      let sr = loc & loc.source-location-source-record;
      if (sr)
        locator-to-file-uri(sr.source-record-location)
      end
    end method,
    method source-range (loc)
      let sr = loc & loc.source-location-source-record;
      if (~sr)
        make-lsp-range(make-lsp-position(0, 0), make-lsp-position(0, 0))
      else
        let soff = loc.source-location-start-offset;
        // sr.source-record-start-line is the number of Dylan Interchange Format
        // header lines.
        let start-line = soff.source-offset-line + sr.source-record-start-line - 1;
        let start-col = soff.source-offset-column;
        let eoff = loc.source-location-end-offset;
        let end-line = eoff.source-offset-line + sr.source-record-start-line - 1;
        let end-col = eoff.source-offset-column;
        make-lsp-range(make-lsp-position(start-line, start-col),
                       make-lsp-position(end-line, end-col));
      end
    end method;
  let warnings-by-uri = make(<string-table>);
  for (warning in warnings)
    let loc = od/environment-object-source-location(project, warning);
    // TODO: what's the right way to present diagnostics that have no source location
    // in LSP?  If none, perhaps just associate them with the current file? lsp-mode
    // explodes if no source is given.
    let uri = if (loc) source-uri(loc) else "/tmp/none" end;
    warnings-by-uri[uri] := add!(element(warnings-by-uri, uri, default: #[]), warning);
  end;
  for (warnings keyed-by uri in warnings-by-uri)
    let diagnostics = make(<stretchy-vector>);
    for (warning in warnings)
      // Unimplemented Diagnostic fields...
      //   "code" - probably not applicable for Open Dylan
      //   "codeDescription" - a URL with more info about the error
      //   "tags" - e.g., deprecated or unused code
      //   "relatedInformation" - e.g., location of colliding definition
      let severity
        = if (instance?(warning, od/<serious-compiler-warning-object>))
            $diagnostic-severity-error
          else
            $diagnostic-severity-warning
          end;
      let diagnostic
        = json("uri", uri,
               "range", source-range(od/environment-object-source-location(project, warning)),
               "severity", severity,
               "source", "Open Dylan",
               "message", od/compiler-warning-full-message(project, warning));
      add!(diagnostics, diagnostic);
    end for;
    send-notification(session, "textDocument/publishDiagnostics",
                      json("uri", uri,
                           "diagnostics", diagnostics));
  end;
  // Clear diagnostics for URIs that no longer have any, but leave those of other projects
  // alone. Building a project also builds the libraries it uses, so diagnostics for this
  // project's own files may have been reported by a different project.
  let source-uris = map(method (source-record)
                          locator-to-file-uri(source-record.source-record-location)
                        end,
                        od/project-sources(project));
  for (old-uri in key-sequence($diagnostics-projects))
    if (~element(warnings-by-uri, old-uri, default: #f)
          & ($diagnostics-projects[old-uri] == project
               | member?(old-uri, source-uris, test: \=)))
      send-notification(session, "textDocument/publishDiagnostics",
                        json("uri", old-uri,
                             "diagnostics", #[]));
      remove-key!($diagnostics-projects, old-uri);
    end;
  end;
  for (_ keyed-by uri in warnings-by-uri)
    $diagnostics-projects[uri] := project;
  end;
end function;
