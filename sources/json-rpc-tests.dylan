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
