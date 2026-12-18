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

  // Recognize the JSON-compatible subset of derived Lean Repr output.
  // Consume whole string literals so braces and ":=" inside them stay intact.
  // Never evaluate printed code. JSON.parse checks the resulting structure.
  function leanRecord(raw) {
    const token = /\s*("(?:[^"\\]|\\.)*"|([\p{L}_][\p{L}\p{M}\p{N}_'?!]*)\s*:=|some\b|none\b|true\b|false\b|-?\d+(?:\.\d+)?(?:[eE][+-]?\d+)?|[{}[\],])/uy;
    const parts = [];
    let depth = 0;
    let fields = 0;
    do {
      const match = token.exec(raw);
      if (!match) return;
      const [, text, field] = match;
      if (field) {
        fields++;
        parts.push(JSON.stringify(field) + ':');
      } else if (text === 'none') {
        parts.push('null');
      } else if (text !== 'some') {
        if (text === '{') depth++;
        if (text === '}') depth--;
        parts.push(text);
      }
    } while (depth > 0);
    const rest = raw.slice(token.lastIndex);
    if (!fields || (rest.trim() && !/^[ \t]*\r?\n/.test(rest))) return;
    return {
      json: parts.join(' '),
      record: raw.slice(0, token.lastIndex),
      extra: rest.replace(/^[ \t]*\r?\n/, '').trimEnd()
    };
  }

  // Leave headings, tables and unrelated Markdown output alone.
  function jsonView(model) {
    const raw = model.data['text/plain'];
    if (typeof raw !== 'string' || raw !== model.data['text/markdown'] ||
        !/^\s*[{\[]/.test(raw)) return;
    const lean = /^\s*\{\s*[\p{L}_]/u.test(raw) ? leanRecord(raw) : undefined;
    let exact = true;
    try {
      const data = JSON.parse(lean?.json ?? raw, (key, value, context) => {
        if (typeof value === 'number' && (!Number.isFinite(value) ||
            (Number.isInteger(value) && !Number.isSafeInteger(value)) ||
            context?.source !== String(value))) exact = false;
        return value;
      });
      const schema = data?.type === 'object' && data.properties;
      const root = lean ? 'Lean record' : schema ? 'JSON Schema' : 'JSON';
      return { raw, data, exact, root, lean };
    } catch {
      return;
    }
  }

  function sourceView(title, text) {
    const source = document.createElement('details');
    const label = document.createElement('summary');
    label.textContent = title;
    label.style.cssText = 'cursor:pointer;width:fit-content;color:var(--jp-content-link-color);margin-top:6px';
    const pre = document.createElement('pre');
    pre.style.cssText = 'padding:10px;background:var(--jp-layout-color1);max-height:24em;overflow:auto';
    pre.textContent = text;
    source.append(label, pre);
    return source;
  }

  // Each notebook owns a render registry. Adapt the view, never the saved
  // output or kernel state. JupyterLab's JSON renderer handles search and folds.
  function installJsonView(app, PanelLayout) {
    const installed = new WeakSet();
    app.docRegistry.addWidgetExtension('Notebook', {
      createNew(panel, context) {
        const registry = panel.content.rendermime;
        const markdown = 'text/markdown';
        const json = 'application/json';
        const factory = registry.getFactory(markdown);
        if (installed.has(registry) || !factory) return;
        installed.add(registry);
        registry.addFactory({
          ...factory,
          mimeTypes: [markdown],
          createRenderer(options) {
            const widget = factory.createRenderer(options);
            if (context.model.defaultKernelName !== 'commander4-lean') return widget;
            const original = widget.renderModel.bind(widget);
            let tree;
            widget.renderModel = async (model, ...args) => {
              tree?.dispose();
              tree = null;
              const view = jsonView(model);
              if (!view) {
                widget.addClass('jp-RenderedMarkdown');
                widget.addClass('jp-RenderedHTMLCommon');
                return original(model, ...args);
              }
              widget.removeClass('jp-RenderedMarkdown');
              widget.removeClass('jp-RenderedHTMLCommon');
              widget.node.replaceChildren();
              const source = view.exact
                ? sourceView('Formatted JSON', JSON.stringify(view.data, null, 2))
                : sourceView('Original output', view.raw);
              if (!view.exact || !registry.getFactory(json)) {
                source.open = true;
                widget.node.append(source);
                return;
              }
              if (!widget.layout) widget.layout = new PanelLayout();
              tree = registry.createRenderer(json);
              widget.layout.addWidget(tree);
              // The standalone JSON renderer normally claims its parent's full height.
              tree.node.style.height = 'auto';
              tree.node.style.fontFamily = 'var(--jp-code-font-family)';
              widget.node.append(source);
              if (view.lean) {
                widget.node.append(sourceView('Original Lean record', view.lean.record));
                if (view.lean.extra) {
                  const lines = document.createElement('pre');
                  lines.style.cssText = 'white-space:pre-wrap;overflow-wrap:anywhere;line-height:1.6;border-top:1px solid var(--jp-border-color2);margin-top:8px;padding-top:8px';
                  lines.textContent = view.lean.extra;
                  widget.node.append(lines);
                }
              }
              const metadata = { root: view.root, expanded: (view.lean?.record ?? view.raw).length < 600 };
              await tree.renderModel({ data: { [json]: view.data }, metadata: { [json]: metadata } });
            };
            return widget;
          }
        }, registry.getRank(markdown));
      }
    });
  }

  // Resolve JupyterLab's own shared modules. No external assets.
  let shared;
  async function hostModule(id) {
    const versions = Object.values(shared[id]);
    const entry = versions.find(v => v.loaded) || versions[0];
    return (await entry.get())();
  }
  const containers = window._JUPYTERLAB ||= {};
  containers[name] = {
    init(scope) { shared = scope; },
    async get(module) {
      if (module !== './extension') throw new Error('Unknown Lean extension module');
      const { IEditorLanguageRegistry, EditorLanguageRegistry } = await hostModule('@jupyterlab/codemirror');
      const { PanelLayout } = await hostModule('@lumino/widgets');
      return () => ({
        id: name + ':syntax',
        autoStart: true,
        requires: [IEditorLanguageRegistry],
        activate(app, registry) {
          installJsonView(app, PanelLayout);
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
