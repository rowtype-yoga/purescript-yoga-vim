import { EditorState, Prec } from "@codemirror/state";
import { EditorView, keymap, drawSelection, panels, placeholder } from "@codemirror/view";
import { history, defaultKeymap, historyKeymap } from "@codemirror/commands";
import { vim, getCM, Vim } from "@replit/codemirror-vim";

export const vimExtension = vim();

export const historyExtension = [history(), keymap.of(historyKeymap)];

export const defaultKeymapExtension = keymap.of(defaultKeymap);

export const drawSelectionExtension = drawSelection();

export const bottomPanelsInImpl = (container) => panels({ bottomContainer: container });

export const lineWrappingExtension = EditorView.lineWrapping;

export const singleLineExtension = EditorState.transactionFilter.of((tr) => (tr.newDoc.lines > 1 ? [] : tr));

export const gridThemeExtension = EditorView.theme({
  "&": { backgroundColor: "transparent", color: "inherit", fontSize: "inherit" },
  "&.cm-focused": { outline: "1px solid var(--accent, currentColor)" },
  ".cm-content": { fontFamily: "inherit", padding: "0", caretColor: "currentColor" },
  ".cm-line": { padding: "0" },
  ".cm-scroller": { fontFamily: "inherit", lineHeight: "inherit" },
  ".cm-cursor, .cm-dropCursor": { borderLeft: "2px solid var(--accent, currentColor)" },
  ".cm-fat-cursor": { background: "var(--accent, currentColor) !important", color: "var(--bg, black) !important" },
  "&:not(.cm-focused) .cm-fat-cursor": { background: "none !important", outline: "none !important" },
});

// Runs before vim sees the key; the handler returns whether it took the key.
export const keydownFirstImpl = (handler) =>
  Prec.highest(EditorView.domEventHandlers({ keydown: (event) => handler(event) }));

export const onDocChangeImpl = (handler) =>
  EditorView.updateListener.of((update) => {
    if (update.docChanged) handler(update.state.doc.toString());
  });

export const onFocusChangeImpl = (handler) =>
  EditorView.updateListener.of((update) => {
    if (update.focusChanged) handler(update.view.hasFocus);
  });

export const mountEditorImpl = (parent, doc, extensions) =>
  new EditorView({ parent, state: EditorState.create({ doc, extensions }) });

export const onVimModeChangeImpl = (view, handler) => getCM(view).on("vim-mode-change", () => handler());

export const vimStateImpl = (view) => {
  const vimState = getCM(view).state.vim;
  const input = vimState.inputState;
  return {
    insertMode: Boolean(vimState.insertMode),
    visualMode: Boolean(vimState.visualMode),
    operator: input.operator ?? null,
    keyBuffer: input.keyBuffer,
    prefixRepeat: input.prefixRepeat,
    motionRepeat: input.motionRepeat,
  };
};

export const enterInsertModeImpl = (view) => Vim.handleKey(getCM(view), "i", "mapping");

export const documentTextImpl = (view) => view.state.doc.toString();

export const replaceDocumentImpl = (view, text) =>
  view.dispatch({ changes: { from: 0, to: view.state.doc.length, insert: text } });

export const hasFocusImpl = (view) => view.hasFocus;

export const focusEditorImpl = (view) => view.focus();

export const destroyEditorImpl = (view) => view.destroy();

export const editorWithinImpl = (element) => {
  const dom = element.querySelector(".cm-editor");
  return dom ? EditorView.findFromDOM(dom) : null;
};

export const typeKeysImpl = (view, keys) => keys.forEach((key) => Vim.handleKey(getCM(view), key, "user"));

export const placeholderImpl = (text) => placeholder(text);
