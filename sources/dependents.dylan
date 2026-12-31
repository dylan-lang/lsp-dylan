Module: lsp-dylan-impl
Synopsis: Find the libraries that use a given library


// The Open Dylan parser decides how to parse a word by calling classify-word-in with the
// module that the code is in. Normally that's a compiler <module>, which only exists once
// the compiler has loaded the library being parsed and all the libraries it uses. We only
// need to recognize "define library" (and "define module", because it's normally in the
// same file) so use this in place of a module, and then nothing needs to be loaded.
define class <dylan-user-context> (<object>)
end class;

define constant $dylan-user-context = make(<dylan-user-context>);

define method od/classify-word-in
    (context :: <dylan-user-context>, word) => (token-class)
  select (word)
    #"library", #"module" => od/$define-body-word-only-token;
    otherwise             => #f; // An ordinary name.
  end
end method;

// Parse `file` and return the names, in lowercase, of the libraries that are used by the
// library it defines. Returns #f if it doesn't define a library.
define function file-used-libraries
    (file :: <file-locator>) => (names :: false-or(<sequence>))
  let directory = file.locator-directory;
  // There is always one ID per file, in practice.
  let id = first(file-source-record-ids(<file-source-record>, directory, file));
  let source-record = id-as-source-record(<file-source-record>, #f, directory, id);
  // Libraries can only be defined in the dylan-user module, so don't parse other files.
  if (source-record.source-record-module-name == #"dylan-user")
    let record = make(od/<compilation-record>,
                      library: #f,
                      source-record: source-record);
    od/compilation-record-module(record) := $dylan-user-context;
    iterate loop (lexer = #f)
      // This skips forms that have syntax errors.
      let (fragment, lexer) = od/read-top-level-fragment(record, lexer);
      if (fragment)
        if (library-definition?(fragment))
          definition-used-libraries(fragment)
        else
          loop(lexer)
        end
      end
    end
  end
end function;

define function library-definition?
    (fragment :: od/<fragment>) => (library? :: <boolean>)
  instance?(fragment, od/<body-definition-fragment>)
    & name-fragment?(od/fragment-define-word(fragment), #"library")
end function;

define function name-fragment?
    (fragment, name :: <symbol>) => (name? :: <boolean>)
  instance?(fragment, od/<name-fragment>) & od/fragment-name(fragment) == name
end function;

// Return the names, in lowercase, of the libraries in the "use" clauses of a "define
// library" form. The parser returns the body of the form as a flat list of tokens, since
// it's up to the macro to interpret them: the name of the library and then clauses that
// are separated by semicolons.
define function definition-used-libraries
    (definition :: od/<body-definition-fragment>) => (names :: <sequence>)
  let names = make(<stretchy-vector>);
  iterate loop (tokens = as(<list>, od/fragment-body-fragment(definition)).tail,
                clause-start? = #t)
    if (~empty?(tokens))
      let token = tokens.head;
      let rest = tokens.tail;
      if (clause-start?
            & name-fragment?(token, #"use")
            & ~empty?(rest)
            & instance?(rest.head, od/<name-fragment>))
        add-new!(names, lowercase(as(<string>, od/fragment-name(rest.head))), test: \=);
      end;
      loop(rest, instance?(token, od/<semicolon-fragment>));
    end;
  end;
  names
end function;

// Return the names of the libraries in `workspace` that use the library named
// `library-name`, directly or indirectly, in an order such that each library comes after
// the ones it uses.
//
// The workspace is considered to be all of the code there is, so libraries outside it
// aren't even read. That includes its dependencies, although they are in its registry.
define function find-dependents
    (workspace :: ws/<workspace>, library-name :: <string>)
 => (library-names :: <sequence>)
  let used-libraries = make(<string-table>);
  for (lid-path keyed-by name in registry-lid-files(workspace))
    if (workspace-file?(workspace, lid-path))
      used-libraries[name] := lid-used-libraries(lid-path); // Registry names are lowercase.
    end;
  end;
  let target = lowercase(library-name);
  let dependent? = make(<string-table>); // Libraries visited so far.
  dependent?[target] := #t;
  let dependents = make(<stretchy-vector>);
  local method visit (name :: <string>) => (dependent? :: <boolean>)
          let known = element(dependent?, name, default: $unfound);
          if (found?(known))
            known
          else
            dependent?[name] := #f; // In case there's a cycle, which is an error.
            // Visit all of the used libraries, not just the first dependent one, so that
            // they're all before this one.
            for (used in element(used-libraries, name, default: #[]))
              if (visit(used))
                dependent?[name] := #t;
              end;
            end;
            if (dependent?[name])
              add!(dependents, name);
            end;
            dependent?[name]
          end
        end method;
  // Sort the names so that the result is predictable.
  do(visit, sort(key-sequence(used-libraries)));
  dependents
end function;

define function lid-used-libraries
    (lid-path :: <file-locator>) => (names :: <sequence>)
  block (return)
    for (file in lid-source-files(lid-path))
      // One missing or malformed file shouldn't prevent finding the library definition.
      block ()
        let names = file-used-libraries(file);
        if (names)
          return(names);
        end;
      exception (err :: <error>)
        log-warning("Error reading source file %s: %s", file, err);
      end;
    end;
    log-debug("lid-used-libraries: No library definition found for %s", lid-path);
    #[]
  exception (err :: <error>)
    log-warning("Error reading LID file %s: %s", lid-path, err);
    #[]
  end
end function;

// Is `file` part of the workspace itself, as opposed to one of its dependencies, which
// Deft may install in the workspace's _packages directory, or a library elsewhere?
define function workspace-file?
    (workspace :: ws/<workspace>, file :: <file-locator>) => (in-workspace? :: <boolean>)
  let root = ws/workspace-directory(workspace);
  let packages = subdirectory-locator(root, "_packages");
  starts-with?(as(<string>, file), as(<string>, root))
    & ~starts-with?(as(<string>, file), as(<string>, packages))
end function;
