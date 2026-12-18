// JupyterLab 4 federated extension. Use the host's CodeMirror instance and theme.
(() => {
  const name = 'commander4-lean-language';
  const words = s => new Set(s.trim().split(/\s+/));
  const keywords = words(
    'import open namespace section end variable universe def abbrev let mut in ' +
    'where do return pure if then else unless match with fun for while repeat ' +
    'try catch finally throw structure inductive class instance deriving extends ' +
    'theorem lemma example by have show from exact apply simp rw intro cases ' +
    'constructor private protected public partial unsafe opaque noncomputable ' +
    'syntax macro elab initialize export set_option scoped infix infixl infixr'
  );
  const commands = words(
    'run runChecked runcmd showCmd display loadConfig configure quiet notebookPrompt ' +
    'call answer trim format instruction session sessionId resume inSession ' +
    'cherrypicker rubric judge totalScore jsonify jeff jeffAs schemaFor validate ' +
    'load exportAs update append act make yolo info saveOrigin loadOrigin joinText ' +
    'parseJSON encodeJSON toJson text origin value'
  );
  const atoms = words('true false some none null');
  const parser = {
    name: 'lean4',
    startState: () => ({ depth: 0, quote: null, definition: false }),
    languageData: { commentTokens: { line: '--', block: { open: '/-', close: '-/' } } },
    token(stream, state) {
      if (state.depth || stream.match('/-', false)) {
        while (!stream.eol()) {
          if (stream.match('/-')) state.depth++;
          else if (stream.match('-/')) {
            if (--state.depth === 0) break;
          } else stream.next();
        }
        return 'comment';
      }
      if (state.quote === null) {
        if (stream.eatSpace()) return null;
        if (stream.match('--')) {
          stream.skipToEnd();
          return 'comment';
        }
        const raw = stream.match(/^r(#*)"/);
        if (raw) state.quote = '"' + raw[1];
        else if (stream.eat('"')) state.quote = '';
      }
      if (state.quote !== null) {
        while (!stream.eol()) {
          if (state.quote === '' && stream.eat('\\')) stream.next();
          else if (stream.match(state.quote || '"')) {
            state.quote = null;
            break;
          } else stream.next();
        }
        return 'string';
      }
      if (stream.match(/^'(?:\\.|[^'\\])'/)) return 'string';
      if (stream.match(/^#[a-zA-Z_][\w?!]*/)) return 'meta';
      if (stream.match(/^(?:0x[\da-fA-F_]+|0b[01_]+|\d[\d_]*(?:\.\d+)?(?:[eE][+-]?\d+)?)/)) return 'number';
      if (stream.match(/^«[^»]*»/)) return 'builtin';
      if (stream.match(/^[\p{L}_][\p{L}\p{M}\p{N}_'?!]*/u)) {
        const word = stream.current();
        if (state.definition) {
          state.definition = false;
          return 'def';
        }
        if (keywords.has(word)) {
          state.definition = /^(def|abbrev|theorem|lemma|structure|inductive|class|let)$/.test(word);
          return 'keyword';
        }
        if (atoms.has(word)) return 'atom';
        if (/^\p{Lu}/u.test(word)) return 'typeName';
        if (commands.has(word)) return 'builtin';
        return 'variableName';
      }
      if (stream.match(/^[←→↔⇒∀∃∧∨¬≤≥≠∈∘λ×⊢:=<>+*/|&!%^~-]+/)) return 'operator';
      if (stream.match(/^[{}()[\]⟨⟩]/)) return 'bracket';
      stream.next();
      return null;
    }
  };

  // Resolve only JupyterLab's shared language registry. No external assets.
  let shared;
  const containers = window._JUPYTERLAB ||= {};
  containers[name] = {
    init(scope) { shared = scope; },
    async get(module) {
      if (module !== './extension') throw new Error('Unknown Lean extension module');
      const versions = shared['@jupyterlab/codemirror'];
      const entry = Object.values(versions).find(v => v.loaded) || Object.values(versions)[0];
      const { IEditorLanguageRegistry, EditorLanguageRegistry } = (await entry.get())();
      return () => ({
        id: name + ':syntax',
        autoStart: true,
        requires: [IEditorLanguageRegistry],
        activate(app, registry) {
          if (registry.findByMIME('text/x-lean4', true)) return;
          registry.addLanguage({
            name: 'lean4', displayName: 'Lean 4', alias: ['lean'],
            mime: 'text/x-lean4', extensions: ['lean'],
            support: EditorLanguageRegistry.legacy(parser)
          });
        }
      });
    }
  };
})();
