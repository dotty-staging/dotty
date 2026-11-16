// Minimal language server for Magic.
//
// Syntax highlighting is provided declaratively by the TextMate grammar in
// syntaxes/magic.tmLanguage.json and does not go through this server.
// The server currently only tracks open documents; language features
// (diagnostics, completion, hover, semantic tokens, ...) can be added here.

import {
  createConnection,
  InitializeParams,
  InitializeResult,
  ProposedFeatures,
  TextDocuments,
  TextDocumentSyncKind,
} from "vscode-languageserver/node";
import { TextDocument } from "vscode-languageserver-textdocument";

const connection = createConnection(ProposedFeatures.all);
const documents = new TextDocuments(TextDocument);

connection.onInitialize((_params: InitializeParams): InitializeResult => ({
  capabilities: {
    textDocumentSync: TextDocumentSyncKind.Incremental,
  },
}));

connection.onInitialized(() => {
  connection.console.log("Magic language server started");
});

documents.listen(connection);
connection.listen();
