Module: dylan-user

define library lsp-dylan-test-suite
  use common-dylan;
  use deft;
  use io;
  use lsp-dylan;
  use strings;
  use system;
  use testworks;
end library;

define module lsp-dylan-test-suite
  use common-dylan;
  use format;
  use locators;
  use lsp-dylan-impl;
  use operating-system;
  use streams;
  use strings;
  use testworks;
  use workspaces, prefix: "ws/";
end module;
