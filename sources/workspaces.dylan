Module: lsp-dylan-impl
Synopsis: Find workspaces, and the libraries and files in them


// Find the workspace root. The "rootUri" LSP parameter takes precedence over
// the deprecated "rootPath" LSP parameter. We first look for a `deft`
// workspace root containing the file and then fall back to the nearest
// directory containing a `registry` directory. This should work for
// `deft` users and others equally well.
define function find-workspace-root
    (root-uri, root-path) => (root :: false-or(<directory-locator>))
  let directory
    = if (root-uri)
        file-uri-to-locator(ensure-trailing-slash(root-uri))
      elseif (root-path)
        as(<directory-locator>, root-path)
      end;
  let workspace = ws/find-workspace-file(directory)
                    & ws/load-workspace(directory: directory);
  if (workspace)
    ws/workspace-directory(workspace)
  else
    // Search up from `directory` to find the directory containing the
    // "registry" directory.
    iterate loop (dir = directory)
      if (dir)
        let registry-dir = subdirectory-locator(dir, "registry");
        if (file-exists?(registry-dir))
          dir
        else
          loop(dir.locator-directory)
        end
      end
    end
  end
end function;

// Find the name of the library to open for `file`.  This is the library in the file's
// workspace that contains the file or, if no library contains the file (for example,
// because it hasn't been added to a LID file yet), the workspace's default library.
// Signals an error if there is no library to open.
//
// TODO(cgay): This always opens the project via the registry because when it's opened
//   via the .lid file directly the database doesn't get opened for reasons as yet
//   unknown.
define function find-project-name
    (file :: <file-locator>) => (name :: <string>)
  let workspace
    = ws/load-workspace(directory: file.locator-directory); // May signal <workspace-error>
  let library-name = find-library-containing-file(workspace, file);
  if (library-name)
    log-debug("find-project-name: Library %= contains %s", library-name, file);
    library-name
  else
    let default-name = default-library-name(workspace);
    if (default-name)
      log-debug("find-project-name: No library contains %s, using workspace default"
                  " library %=", file, default-name);
      default-name
    else
      error("Dylan workspace has no default library; no .lid files created yet?"
              " See https://opendylan.org/package/deft/index.html#workspaces"
              " for how to configure a default project.");
    end
  end
end function;

// Return the name of the default library in `workspace`, if any, in lowercase so that it
// matches the names returned by registry-lid-files. Library names aren't case sensitive.
define function default-library-name
    (workspace :: ws/<workspace>) => (name :: false-or(<string>))
  let name = ws/workspace-default-library-name(workspace);
  name & lowercase(name)
end function;

// Find the library in `workspace` that has `file` as one of its source files. If there is
// more than one, prefer the workspace's default library and otherwise choose the first one
// alphabetically, so that the result is predictable.
//
// This uses the workspace's registry, which `deft update` creates, because projects are
// opened via the registry anyway, and it includes the workspace's dependencies. Don't use
// ws/lids-by-library et al for this. They may install packages, and write messages about
// it to standard output, which is where LSP messages go.
define function find-library-containing-file
    (workspace :: ws/<workspace>, file :: <file-locator>)
 => (library-name :: false-or(<string>))
  let file = simplify-locator(file);
  let names = make(<stretchy-vector>);
  for (lid-path keyed-by name in registry-lid-files(workspace))
    block ()
      if (lid-file-contains?(lid-path, file))
        add!(names, name);
      end;
    exception (err :: <error>)
      log-warning("Error reading LID file %s: %s", lid-path, err);
    end;
  end;
  if (names.size > 1)
    log-debug("find-library-containing-file: %s is in libraries %s",
              file, join(sort(names), ", "));
    let default-name = default-library-name(workspace);
    if (member?(default-name, names, test: \=))
      default-name
    else
      sort(names)[0]
    end
  else
    ~empty?(names) & names[0]
  end
end function;

// Return a table that maps the name of each library in the workspace's registry, in
// lowercase, to the locator of its LID file. `deft update` always writes lowercase file
// names, but others also work if the file system isn't case sensitive.
define function registry-lid-files
    (workspace :: ws/<workspace>) => (lid-files :: <string-table>)
  let lid-files = make(<string-table>);
  let abstract-prefix = "abstract://dylan/";
  local method add-registry-file (directory, filename, type)
          let name = lowercase(filename);
          // Platform-specific entries take precedence over generic entries.
          if (type == #"file" & ~element(lid-files, name, default: #f))
            let path = merge-locators(as(<file-locator>, filename), directory);
            let line = with-open-file (stream = path)
                         strip(read-line(stream, on-end-of-stream: ""))
                       end;
            if (starts-with?(line, abstract-prefix))
              line := copy-sequence(line, start: abstract-prefix.size);
            end;
            if (~empty?(line))
              lid-files[name]
                := simplify-locator(merge-locators(as(<file-locator>, line),
                                                   ws/workspace-directory(workspace)));
            end;
          end;
        end method;
  for (platform in list(as(<string>, target-platform-name()), "generic"))
    let directory = subdirectory-locator(ws/registry-directory(workspace), platform);
    if (file-exists?(directory))
      do-directory(add-registry-file, directory);
    end;
  end;
  lid-files
end function;

// Is `file` one of the source files of the LID file `lid-path`?
define function lid-file-contains?
    (lid-path :: <file-locator>, file :: <file-locator>) => (contains? :: <boolean>)
  member?(file, lid-source-files(lid-path), test: \=)
end function;

// Return the locators of the files listed in the "Files" header of the LID file
// `lid-path`, and of any LID files it includes via the "LID" header, in order.
define function lid-source-files
    (lid-path :: <file-locator>) => (files :: <sequence>)
  local
    method resolve (name :: <string>) => (path :: <file-locator>)
      simplify-locator(merge-locators(as(<file-locator>, name),
                                      lid-path.locator-directory))
    end,
    method source-file (name :: <string>) => (path :: <file-locator>)
      // The ".dylan" extension is optional in LID files.
      resolve(if (ends-with?(lowercase(name), ".dylan"))
                name
              else
                concatenate(name, ".dylan")
              end)
    end;
  // The .hdp files for CORBA projects are in the registry before they've been generated.
  if (file-exists?(lid-path))
    let headers = read-file-header(lid-path);
    apply(concatenate,
          map(source-file, element(headers, #"files", default: #())),
          map(compose(lid-source-files, resolve),
              element(headers, #"lid", default: #())))
  else
    #()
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
