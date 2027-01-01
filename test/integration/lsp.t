The language server reports diagnostics and completes top-level names.

  $ cat > requests <<'JSON'
  > {"jsonrpc":"2.0","id":1,"method":"initialize","params":{}}
  > {"jsonrpc":"2.0","method":"textDocument/didOpen","params":{"textDocument":{"uri":"file:///sample.rp","version":1,"text":"square(x) := x*x"}}}
  > {"jsonrpc":"2.0","id":2,"method":"textDocument/completion","params":{"textDocument":{"uri":"file:///sample.rp"}}}
  > {"jsonrpc":"2.0","method":"textDocument/didChange","params":{"textDocument":{"uri":"file:///sample.rp","version":2},"contentChanges":[{"text":"x := TRUE + 1"}]}}
  > {"jsonrpc":"2.0","method":"textDocument/didChange","params":{"textDocument":{"uri":"file:///sample.rp","version":3},"contentChanges":[{"text":"α := 1\nα \\no"}]}}
  > {"jsonrpc":"2.0","id":4,"method":"textDocument/completion","params":{"textDocument":{"uri":"file:///sample.rp"},"position":{"line":1,"character":5}}}
  > {"jsonrpc":"2.0","id":3,"method":"shutdown","params":{}}
  > {"jsonrpc":"2.0","method":"exit"}
  > JSON
  $ rupam-dev frame < requests | rupam lsp | rupam-dev unframe
  {"id":1,"jsonrpc":"2.0","result":{"capabilities":{"completionProvider":{"triggerCharacters":["\\"]},"textDocumentSync":1}}}
  {"jsonrpc":"2.0","method":"textDocument/publishDiagnostics","params":{"diagnostics":[],"uri":"file:///sample.rp","version":1}}
  {"id":2,"jsonrpc":"2.0","result":[{"detail":"(Number) -> Number","label":"square"}]}
  {"jsonrpc":"2.0","method":"textDocument/publishDiagnostics","params":{"diagnostics":[{"message":"Expected Number, found Bool","range":{"end":{"character":13,"line":0},"start":{"character":5,"line":0}},"severity":1,"source":"rupam"}],"uri":"file:///sample.rp","version":2}}
  {"jsonrpc":"2.0","method":"textDocument/publishDiagnostics","params":{"diagnostics":[{"message":"Unexpected character '\\\\'","range":{"end":{"character":3,"line":1},"start":{"character":2,"line":1}},"severity":1,"source":"rupam"}],"uri":"file:///sample.rp","version":3}}
  {"id":4,"jsonrpc":"2.0","result":[{"detail":"∉","filterText":"\\notin","label":"\\notin","textEdit":{"newText":"∉","range":{"end":{"character":5,"line":1},"start":{"character":2,"line":1}}}}]}
  {"id":3,"jsonrpc":"2.0","result":null}
