// Kotlin language features that answer by pattern, as a language server
// would, so the suite tries CodeCloud's use of them without installing
// one, and symbols for Nimbus. package.json declares both languages, and
// Nimbus's grammar. A declaration is a type, a cloud, or a method header,
// and a reference any word of the same spelling.
const vscode = require('vscode');

const typePattern = /\b(class|interface|enum|record|cloud)\s+([A-Za-z_]\w*)/g;
const methodPattern = /^\s*(?:(?:public|private|protected|static|final|abstract|synchronized)\s+)*[\w<>[\],.]+\s+([a-z_]\w*)\s*\(/;

function declarations(document) {
  const found = [];
  for (let line = 0; line < document.lineCount; line++) {
    const text = document.lineAt(line).text;
    for (const match of text.matchAll(typePattern)) {
      found.push({ name: match[2], kind: vscode.SymbolKind.Class, line, column: match.index + match[0].length - match[2].length });
    }
    const method = methodPattern.exec(text);
    if (method) {
      found.push({ name: method[1], kind: vscode.SymbolKind.Method, line, column: text.indexOf(method[1]) });
    }
  }
  return found;
}

function occurrences(document, word) {
  const found = [];
  const pattern = new RegExp(`\\b${word}\\b`, 'g');
  for (let line = 0; line < document.lineCount; line++) {
    for (const match of document.lineAt(line).text.matchAll(pattern)) {
      found.push(new vscode.Range(line, match.index, line, match.index + word.length));
    }
  }
  return found;
}

async function kotlinDocuments() {
  const files = await vscode.workspace.findFiles('**/*.kt');
  return Promise.all(files.map((file) => vscode.workspace.openTextDocument(file)));
}

function wordAt(document, position) {
  const range = document.getWordRangeAtPosition(position);
  return range && document.getText(range);
}

const legend = new vscode.SemanticTokensLegend(['class'], ['declaration']);

function activate(context) {
  const kotlin = { language: 'kotlin' };
  context.subscriptions.push(
    vscode.languages.registerDocumentSymbolProvider([kotlin, { language: 'nimbus' }], {
      provideDocumentSymbols(document) {
        return declarations(document).map(({ name, kind, line, column }) => {
          const range = new vscode.Range(line, column, line, column + name.length);
          return new vscode.DocumentSymbol(name, '', kind, document.lineAt(line).range, range);
        });
      },
    }),
    vscode.languages.registerDocumentSemanticTokensProvider(kotlin, {
      async provideDocumentSemanticTokens(document) {
        const typeNames = new Set((await kotlinDocuments()).flatMap((other) =>
          declarations(other).filter(({ kind }) => kind === vscode.SymbolKind.Class).map(({ name }) => name)));
        const declared = new Set(declarations(document).map(({ line, column }) => `${line}:${column}`));
        const builder = new vscode.SemanticTokensBuilder(legend);
        const ranges = [...typeNames].flatMap((name) => occurrences(document, name))
          .sort((first, second) => first.start.line - second.start.line || first.start.character - second.start.character);
        for (const range of ranges) {
          const declaration = declared.has(`${range.start.line}:${range.start.character}`);
          builder.push(range, 'class', declaration ? ['declaration'] : []);
        }
        return builder.build();
      },
    }, legend),
    vscode.languages.registerHoverProvider(kotlin, {
      provideHover(document, position) {
        const word = wordAt(document, position);
        return word && new vscode.Hover(new vscode.MarkdownString(`**${word}**, as the provider answers`));
      },
    }),
    vscode.languages.registerDefinitionProvider(kotlin, {
      async provideDefinition(document, position) {
        const word = wordAt(document, position);
        for (const other of await kotlinDocuments()) {
          const found = declarations(other).find(({ name }) => name === word);
          if (found) {
            return new vscode.Location(other.uri, new vscode.Position(found.line, found.column));
          }
        }
        return undefined;
      },
    }),
    vscode.languages.registerReferenceProvider(kotlin, {
      async provideReferences(document, position) {
        const word = wordAt(document, position);
        if (!word) return [];
        return (await kotlinDocuments()).flatMap((other) =>
          occurrences(other, word).map((range) => new vscode.Location(other.uri, range)));
      },
    }));
}

module.exports = { activate };
