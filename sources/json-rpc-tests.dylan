Module: lsp-dylan-test-suite

define test test-send-request ()
  let session = make(<stdio-session>,
                     input-stream: make(<string-stream>),
                     output-stream: make(<string-stream>, direction: #"output"));
  send-request(session, "MakeWhirledPeas", json("param1", 1));
  assert-equal(1, session.session-id);
  let output = session.session-output-stream.stream-contents;
  assert-true(starts-with?(output, "Content-Length: "));
  assert-true(find-substring(output, "param1"));
end test;

define test test-error-in-request-handler ()
  let session = make(<stdio-session>,
                     input-stream: make(<string-stream>),
                     output-stream: make(<string-stream>, direction: #"output"));
  // The handler signals an error because there are no params.
  invoke-message-handler("textDocument/hover", session, 7, #f);
  let output = session.session-output-stream.stream-contents;
  assert-true(find-substring(output, "\"id\":7"));
  assert-true(find-substring(output, "\"error\":"));
  // Notifications have no id and must not be responded to.
  invoke-message-handler("textDocument/didOpen", session, #f, #f);
  assert-equal("", session.session-output-stream.stream-contents);
end test;

define test test-receive-response ()
  local method message (json :: <string>)
          format-to-string("Content-Length: %d\r\n\r\n%s", json.size, json)
        end;
  let input = concatenate(message("""{"jsonrpc":"2.0","id":0,"result":"peas"}"""),
                          message("""{"jsonrpc":"2.0","id":1,"error":{"code":-32601}}"""),
                          message("""{"jsonrpc":"2.0","method":"exit"}"""));
  let session = make(<stdio-session>,
                     input-stream: make(<string-stream>, contents: input),
                     output-stream: make(<string-stream>, direction: #"output"));
  let results = make(<stretchy-vector>);
  local method callback (session, id, result)
          add!(results, pair(id, result));
        end;
  send-request(session, "one", #f, callback: callback);
  send-request(session, "two", #f, callback: callback);
  // This processes both responses before it returns the next message.
  assert-equal("exit", receive-message(session));
  assert-equal(1, results.size);
  assert-equal(pair(0, "peas"), results[0]);
end test;
