Module: lsp-dylan-impl
Synopsis: Handlers for the messages that the client sends
Author: Peter
Copyright: 2019

// Handlers are roughly grouped together by type. For example, initialization,
// textDocument/*, workspace/*, etc.
//
// Requests have an id, and handlers for them must call send-response or
// send-error-response with that id, or else the client waits for a response.
// Notifications have no id, so id is #f, and they must not be responded to.

// Maps handler name strings like "textDocument/definition" to the
// corresponding handler function.
define constant $lsp-message-handlers = make(<string-table>);

// Define a function named handle-<name> and register it as the handler for the LSP
// method <name>. For example,
//
//   define handler textDocument/hover
//       (session :: <session>, id, params)
//     ...
//   end handler;
//
// `params` is the "params" attribute of the message, or #f if it has none.
define macro handler-definer
    { define handler ?:name (?args:*) ?:body end }
 => { define function "handle-" ## ?name (?args) ?body end;
      begin
        // This depends on the probably-unspecified behavior that case is
        // preserved for ?"name".
        $lsp-message-handlers[?"name"] := "handle-" ## ?name;
      end }
end macro;

// Call the handler for the method `name`. If there's an error in the handler, log it and,
// for a request, send an error response, unless *debug-mode?* is true.
define function invoke-message-handler
    (name :: <string>, session :: <session>, id, params) => ()
  let fn = element($lsp-message-handlers, name, default: #f);
  if (fn)
    block ()
      fn(session, id, params);
    exception (err :: <error>, test: method (_) ~*debug-mode?* end)
      log-error("Error handling message %= (id=%s): %s",
                name, id, err);
      if (id)
        send-error-response(session, id, $internal-error,
                            error-message: format-to-string("%s", err));
      end;
    end;
  else
    // Respond to any other request with a not-implemented error.
    // Drop notifications, which are distinguished by not having an id.
    log-debug("%s method %= is not yet implemented.",
              if (id) "Request" else "Notification" end,
              name);
    if (id)
      send-error-response(session, id, $method-not-found);
    end;
  end;
end function;

// Initialize logging/tracing and store the workspace root for later.  Transmit
// the static capabilities of this server.  In the future we can register
// capabilities dynamically by sending messages back to the client; this seems
// to be the preferred 'new' way to do things.
// https://microsoft.github.io/language-server-protocol/specifications/specification-3-15/#initialize
define handler initialize
    (session :: <session>, id, params)
  // receive-raw-message doesn't log this message because tracing is off until we
  // process the "trace" parameter, below, so log it here. The params for this
  // method are copious, so we log them with pretty printing.
  log-debug("initialize(%=, %=, %s)",
            session, id,
            with-output-to-string (s)
              print-json(params, s, indent: 2)
            end);
  let trace = element(params, "trace", default: "off");
  select (trace by \=)
    "off" =>
      *trace-messages?* := #f;
      *trace-verbose?* := #f;
    "messages" =>
      *trace-messages?* := #t;
      *trace-verbose?* := #f;
    "verbose" =>
      *trace-messages?* := #t;
      *trace-verbose?* := #t;
    otherwise =>
      log-error("initialize: trace must be 'off', 'messages' or 'verbose', not %=",
                trace);
  end select;
  log-debug("initialize: debug: %s, messages: %s, verbose: %s",
            *debug-mode?*, *trace-messages?*, *trace-verbose?*);

  // The initialize message may be received multiple times and we don't want
  // to change the working directory each time. Need to re-use the same _build
  // directory to keep build times short. (Should this be ~== $session-active ?)
  if (session.session-state == $session-preinit)
    let root-uri  = element(params, "rootUri", default: #f);
    let root-path = element(params, "rootPath", default: #f);
    // TODO(cgay): Both rootPath and rootUri are deprecated in favor of
    // workspaceFolders, but lsp-mode doesn't send workspaceFolders.
    // Does VS Code send it?
    session.session-root := find-workspace-root(root-uri, root-path);
    if (session.session-root)
      log-info("Found Dylan workspace root: %s", session.session-root);
      working-directory() := session.session-root;
    end;
    log-info("Dylan LSP server working directory: %s", working-directory());
    session.session-state := $session-active
  end;

  // Return the capabilities of this server
  // TODO(cgay): diagnosticProvider
  let capabilities = json("hoverProvider", #t,
                          "textDocumentSync", 1,
                          "declarationProvider", #t,
                          "definitionProvider", #t,
                          "referencesProvider", #t,
                          "workspaceSymbolProvider", #t);
  let response-params = json("capabilities", capabilities);
  send-response(session, id, response-params);
end handler;

// Handler for 'initialized' message.
//
// Example: {"jsonrpc":"2.0","method":"initialized","params":{}}
//
// Start the compiler session. This is also where we could register capabilities
// dynamically, with a "client/registerCapability" request, but for now they're
// all in the response to the 'initialize' message.
define handler initialized
    (session :: <session>, id, params)
  show-info(session, "Dylan LSP server started.");
  let in-stream = make(<string-stream>);
  let out-stream = make(<string-stream>, direction: #"output");
  for (var in list("OPEN_DYLAN_RELEASE",
                   "OPEN_DYLAN_RELEASE_BUILD",
                   "OPEN_DYLAN_RELEASE_INSTALL",
                   "OPEN_DYLAN_RELEASE_REGISTRIES",
                   "OPEN_DYLAN_USER_BUILD",
                   "OPEN_DYLAN_USER_INSTALL",
                   "OPEN_DYLAN_USER_PROJECTS",
                   "OPEN_DYLAN_USER_REGISTRIES",
                   "OPEN_DYLAN_USER_ROOT",
                   "PATH"))
    log-debug("initialized: %s=%s", var, environment-variable(var));
  end;
  send-request(session, "workspace/workspaceFolders", #f,
               callback: handle-workspace/workspaceFolders);
  *dylan-compiler* := start-compiler(in-stream, out-stream);
end handler;

// The client is about to tell the server to exit. After this only "exit" is valid. There's
// nothing to clean up, so just respond.
// https://microsoft.github.io/language-server-protocol/specifications/specification-3-15/#shutdown
define handler shutdown
    (session :: <session>, id, params)
  session.session-state := $session-shutdown;
  send-response(session, id, $null);
end handler;

// The client wants the server to exit.
// https://microsoft.github.io/language-server-protocol/specifications/specification-3-15/#exit
define handler exit
    (session :: <session>, id, params)
  session.session-state := $session-killed;
end handler;

// This is the callback for the "workspace/workspaceFolders" request that the server
// sends, above, rather than a handler for a message that the client initiates.
define handler workspace/workspaceFolders
    (session :: <session>, id, params)
  // TODO: handle multi-folder workspaces.
  log-debug("Workspace folders were received: %=", params);
end handler;

define handler workspace/symbol
    (session :: <session>, id, params)
  // TODO this is only a dummy
  let query = params["query"];
  log-debug("Query: %s", query);
  let range = make-lsp-range(make-lsp-position(0, 0), make-lsp-position(0, 5));
  let symbols = list(json("name", "a-name",
                          "kind", 13,
                          "location", json("range", range,
                                           "uri", "file:///home/peter/Projects/lsp-dylan/lsp-dylan.dylan")));
  send-response(session, id, symbols);
end handler;

define handler workspace/didChangeConfiguration
    (session :: <session>, id, params)
  // NOTE: vscode always sends this just after initialized, whereas
  // emacs does not, so we need to ask for config items ourselves and
  // not wait to be told.
  log-debug("Did change configuration");
  log-debug("Settings: %s", print-json-to-string(params));
  // TODO do something with this info.
end handler;

// Maps text in the compiler's description of a symbol to the text that replaces it in
// hover messages. This removes the module and library from names in the dylan module.
// TODO: make this configurable.
define constant *module-name-replacements*
  = begin
      let t = make(<string-table>);
      t[":dylan:dylan"] := "";
      t
    end;

// Format symbol description into a hover message.
define function format-hover-message
    (text :: <string>) => (hover :: <string>)
  let lines = copy-sequence(split-lines(text), start: 1); // Remove source location info.
  let msg = join(lines, " ", key: strip);
  for (want keyed-by got in *module-name-replacements*)
    let pos = #f;
    while (pos := subsequence-position(msg, got))
      msg := replace-subsequence!(msg, want, start: pos, end: pos + got.size);
    end;
  end;
  msg
end function;

// Show information about a symbol when we hover the cursor over it
// See: https://microsoft.github.io/language-server-protocol/specifications/specification-3-15/#textDocument_hover
// Parameters: textDocument, position, (optional) workDoneToken
// Returns: contents, (optional) range
define handler textDocument/hover
    (session :: <session>, id, params)
  let (doc, line, column)  = textdocumentposition-to-position(params);
  if (~doc)
    let uri = params["textDocument"]["uri"];
    log-debug("textDocument/hover: document %= not found", uri);
    show-error(session, "Document not found: %s", uri);
    send-response(session, id, $null);
  else
    let module = doc.document-module;
    let symbol = module & symbol-at-position(doc, line, column);
    let hover = if (symbol)
                  let txt = describe-symbol(doc.document-project, symbol, module: module);
                  if (txt)
                    let msg = format-hover-message(txt);
                    json("contents", make-lsp-markup-content(msg, markdown?: #f));
                  end;
                else
                  log-debug("textDocument/hover: No data found for %s (line: %=, column: %=)",
                            doc, line, column);
                end;
    send-response(session, id, hover | $null);
  end if;
end handler;

// A document was opened. Open the project for the library that contains it, if it isn't
// open yet.
// https://microsoft.github.io/language-server-protocol/specifications/lsp/3.17/specification/#textDocument_didOpen
define handler textDocument/didOpen
    (session :: <session>, id, params)
  let textDocument = params["textDocument"];
  let uri = textDocument["uri"];
  if (textDocument["languageId"] ~= "dylan")
    // Not sure how we would ever end up here, but...
    show-info(session, "Ignoring non Dylan file: %s", uri)
  else
    let text = textDocument["text"];
    let document = register-file(uri, text); // TODO(cgay): check if already registered first.
    let file = file-uri-to-locator(uri);
    let (project, name, opened?) = ensure-project-open(file);
    document.document-project := project;
    if (~project)
      show-error(session, "Couldn't open project %=."
                   " Try running `deft update` and `deft build -a`.", name);
    elseif (opened?)
      show-info(session, "Opened project %s", name);
    else
      let module = document.document-module;
      if (module)
        log-debug("textDocument/didOpen: %s belongs to project %s (module: %s)",
                  file, name, module);
      else
        log-debug("textDocument/didOpen: File %s not found in project %s.", file, name);
        show-error(session, "File %s not found in project %s.", file, name);
      end;
    end if;
  end if;
end handler;

// A document was saved. For Emacs, this is called when M-x lsp is executed on a new
// file. For now we don't care about the message at all, we just trigger a compilation of
// the project that contains the file, and of the projects that use that project.
// https://microsoft.github.io/language-server-protocol/specifications/specification-3-15/#textDocument_didSave
define handler textDocument/didSave
    (session :: <session>, id, params)
  let textDocument = params["textDocument"];
  let uri = textDocument["uri"];
  let file = file-uri-to-locator(uri);
  // Look for the project again, rather than using document-project, because the file may
  // have been added to a library since it was opened.
  let (project, name) = ensure-project-open(file);
  log-debug("textDocument/didSave: URI %s, project = %=", uri, project);
  let document = element($documents, uri, default: #f);
  if (document)
    document.document-project := project;
  end;
  if (project)
    build-and-publish-diagnostics(session, project, name);
    if (*build-dependents?*)
      // Building the dependents can take a while, so don't make the user wait for the
      // results from the project they're working on.
      flush(session);
      build-dependents(session, file, name);
    end;
  else
    show-error(session, "Couldn't open project %=, so %s was not compiled.", name, uri);
  end;
end handler;

// I (cgay) am not sure what we're meant to do with these messages. Theoretically we
// could use them to update OD's in-memory sources, do a build or just a parse, and
// report diagnostics, but currently we only build and report diagnostics on /didSave.
// Housel points out that a library-wide rebuild will often be too slow. But with the
// right OD interfaces maybe....
// https://microsoft.github.io/language-server-protocol/specifications/specification-3-15/#textDocument_didChange
define handler textDocument/didChange
    (session :: <session>, id, params)
  let text-document = params["textDocument"];
  let uri = text-document["uri"];
  let document = element($documents, uri, default: #f);
  if (document)
    let changes = params["contentChanges"];
    for (change in changes)
      apply-change(session, document, change);
    end;
  else
    // TODO: handlers should just signal an error of a certain type and
    // invoke-message-handler should DTRT.
    show-error(session, "Document not found on server: %s", uri);
  end;
end handler;

// Apply one change to a document. The change is a
// TextDocumentContentChangeEvent json object that has a "text" attribute and optional
// "range" attribute. If there is no range then text contains the entire new document.
define function apply-change
    (session :: <session>, document :: <open-document>, change :: <string-table>) => ()
  let text = change["text"];
  let range = element(change, "range", default: #f);
  if (range)
    show-error(session, "didChange doesn't support ranges yet");
  else
    log-debug("document replaced: %s", document.document-uri);
    document-lines(document) := split-lines(text);
  end;
end function;

// Jump to Declaration
// https://microsoft.github.io/language-server-protocol/specifications/lsp/3.17/specification/#textDocument_declaration
// In 'Dylan world' this means jump to the generic function if there is one
define handler textDocument/declaration
    (session :: <session>, id, params)
  let (doc, line, column) = textdocumentposition-to-position(params);
  let location = $null;
  if (~doc)
    let uri = params["textDocument"]["uri"];
    log-debug("textDocument/declaration: document not found: %=", uri);
    // TODO: do we need both show-error and send-response?
    show-error(session, "Document not found: %s", uri);
  else
    let module = doc.document-module;
    let symbol = module & symbol-at-position(doc, line, column);
    if (symbol)
      let lookups = lookup-symbol(doc.document-project, symbol, module: module);
      if (~empty?(lookups))
        location := first(lookups);
      else
        log-debug("textDocument/declaration: symbol %=, not found", symbol);
      end;
    else
      log-debug("textDocument/declaration: no symbol at position, nothing to look up");
      show-info(session, "No symbol found at current position.");
    end;
  end;
  send-response(session, id, location);
end handler;


// Jump to definition.
// https://microsoft.github.io/language-server-protocol/specifications/specification-3-15/#textDocument_definition
define handler textDocument/definition
    (session :: <session>, id, params)
  let (doc, line, column) = textdocumentposition-to-position(params);
  let locations = $null;
  if (~doc)
    let uri = params["textDocument"]["uri"];
    log-debug("textDocument/definition: document not found: %=", uri);
    show-error(session, "Document not found: %s", uri);
  else
    let module = doc.document-module;
    let symbol = module & symbol-at-position(doc, line, column);
    if (symbol)
      locations := lookup-symbol(doc.document-project, symbol, module: module);
      if (empty?(locations))
        log-debug("textDocument/definition: symbol %=, not found", symbol);
      end;
    else
      log-debug("textDocument/definition: no symbol at position, nothing to look up");
      show-info(session, "No symbol found at current position.");
    end;
  end;
  send-response(session, id, locations);
end handler;

// Find references to a symbol
// See https://microsoft.github.io/language-server-protocol/specifications/lsp/3.17/specification/#textDocument_references
define handler textDocument/references
    (session :: <session>, id, params)
  let (doc, line, column) = textdocumentposition-to-position(params);
  let context = params["context"];
  let include-declaration = context["includeDeclaration"];
  let locations = $null;
  if (~doc)
    let uri = params["textDocument"]["uri"];
    log-debug("textDocument/references: document %= not found", uri);
    show-error(session, "Document not found: %s", uri);
  else
    let module = doc.document-module;
    let symbol = module & symbol-at-position(doc, line, column);
    if (symbol)
      let env-object = get-environment-object(doc.document-project, symbol, module: module);
      if (~env-object)
        show-error(session, "No definition found for %=", symbol);
      else
        let references = all-references(doc.document-project, env-object,
                                        include-self?: include-declaration);
        if (~empty?(references))
          locations := map(method(reference)
                             let source-location = get-location(doc.document-project, reference);
                             source-location-to-lsp-location(source-location);
                           end, references);
        end;
      end;
    end;
  end;
  send-response(session, id, locations);
end handler;

// Look up a symbol and return a sequence of all the locations where it is defined, as LSP
// Location objects. If it's a generic function the first one is the generic function
// itself, unless it's implicitly defined, and the others are its methods.
define function lookup-symbol
    (project :: od/<project-object>, symbol :: <string>, #key module)
 => (symbols :: <sequence>)
  let object = get-environment-object(project, symbol, module: module);
  if (object)
    let defs = all-definitions(project, object);
    let locs = map(curry(get-location, project), defs);
    map(source-location-to-lsp-location, locs);
  else
    #()
  end if;
end function;

// Convert a <source-location> to LSP's Location object
define function source-location-to-lsp-location
    (source-location :: <source-location>) => (location :: <object>)
  let source-record = source-location.source-location-source-record;
  let absolute-path = source-record.source-record-location;
  let (name, start-line)
    = source-line-location(source-record, source-location.source-location-start-line);
  let (name, end-line)
    = source-line-location(source-record, source-location.source-location-end-line);
  let start-column = source-location.source-location-start-column;
  let end-column = source-location.source-location-end-column;
  let uri = locator-to-file-uri(absolute-path);
  make-lsp-location(uri, start-line - 1, start-column, end-line - 1, end-column);
end function;

// Local Variables:
// indent-tabs-mode: nil
// End:
