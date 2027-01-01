Module: lsp-dylan-impl
Synopsis: The documents that are open in the client


// Maps URI strings to <open-document> objects.
define constant $documents = make(<string-table>);

// Represents one open file (given to us by textDocument/didOpen)
define class <open-document> (<object>)
  // The original URI string passed to us by the client to open this document.
  constant slot document-uri :: <string>,
    required-init-keyword: uri:;
  // The project in which to look up names used in this document, or #f if it couldn't be
  // opened.
  slot %document-project :: false-or(od/<project-object>) = #f;
  // Computed lazily from %document-project.
  slot %document-module :: false-or(od/<module-object>) = #f,
    init-keyword: module:;
  // The current text, which may not have been saved, without line terminators.
  slot document-lines :: <sequence>,
    required-init-keyword: lines:;
end class;

define method print-object
    (document :: <open-document>, stream :: <stream>) => ()
  printing-object (document, stream)
    print(document.document-uri, stream);
  end;
end method;


define method document-project
    (document :: <open-document>) => (project :: false-or(od/<project-object>))
  document.%document-project
end method;

define method document-project-setter
    (project :: false-or(od/<project-object>), document :: <open-document>)
 => (project :: false-or(od/<project-object>))
  if (project ~== document.%document-project)
    document.%document-module := #f; // It belongs to the old project.
  end;
  document.%document-project := project
end method;

// The module that names in the document are looked up in, or #f if it isn't known, for
// example because the file isn't part of the project.
define method document-module
    (document :: <open-document>) => (module :: false-or(od/<module-object>))
  if (document.document-project)
    ensure-project-current(document.document-project);
  end;
  document.%document-module
    | if (document.document-project)
        let file = file-uri-to-locator(document.document-uri);
        let mod = od/file-module(document.document-project, file);
        mod & (document.%document-module := mod)
      end
end method;

// Remember the contents of a document that the client opened.
define function register-file
    (uri, contents) => (document :: <open-document>)
  log-debug("register-file(%=)", uri);
  let lines = split-lines(contents);
  $documents[uri] := make(<open-document>, uri: uri, lines: lines);
end function;

// Characters that are part of the Dylan "name" BNF.
define constant $dylan-name-characters
  = "abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ0123456789!&*<>|^$%@_-+~?/=";

// Characters that are part of the Dylan "name" BNF but can't be the first character of a
// name that contains letters. For example, "~foo?" is the operator "~" and the name "foo?".
define constant $non-leading-name-characters = "-+~?/=";

// Given a document and a position, find the Dylan name (identifier) that is at
// (or immediately precedes) this position. If the position is, for example,
// the open paren following a function name, we should still find the name. If
// there is no name at position, return #f. Line and column are zero-based.
//
// Operators before the name, as in "~foo?", aren't part of the result, even if the
// position is on the operator. A name that has no letters, such as "~=", is returned
// unchanged.
define function symbol-at-position
    (doc :: <open-document>, line, column) => (symbol :: false-or(<string>))
  if (line >= 0
        & line < size(doc.document-lines)
        & column >= 0
        & column <= size(doc.document-lines[line]))
    let line = doc.document-lines[line];
    local method name-character?(c) => (well? :: <boolean>)
            member?(c, $dylan-name-characters)
          end;
    let symbol-start = column;
    let symbol-end = column;
    while (symbol-start > 0 & name-character?(line[symbol-start - 1]))
      symbol-start := symbol-start - 1;
    end;
    while (symbol-end < size(line) & name-character?(line[symbol-end]))
      symbol-end := symbol-end + 1;
    end while;
    if (any?(alphabetic?, copy-sequence(line, start: symbol-start, end: symbol-end)))
      while (member?(line[symbol-start], $non-leading-name-characters))
        symbol-start := symbol-start + 1;
      end;
    end;
    let name = copy-sequence(line, start: symbol-start, end: symbol-end);
    ~empty?(name) & name
  else
    log-debug("line %d column %d not in range for document %s",
              line, column, doc.document-uri);
    #f
  end
end function;

// Convert TextDocumentPositionParams to (doc, line, column)
// See https://microsoft.github.io/language-server-protocol/specifications/lsp/3.17/specification/#textDocumentPositionParams
// line and column are zero-based
define function textdocumentposition-to-position
    (params :: <object>) => (doc :: false-or(<open-document>), line :: <integer>, column :: <integer>)
  let text-document = params["textDocument"];
  let uri = text-document["uri"];
  let position = params["position"];
  let (line, column) = decode-lsp-position(position);
  let doc = element($documents, uri, default: #f);
  values(doc, line, column)
end function;
