import { EditorState, Prec } from "@codemirror/state";
import { EditorView, keymap, drawSelection } from "@codemirror/view";
import { history, defaultKeymap, historyKeymap } from "@codemirror/commands";
import { vim, getCM, Vim } from "@replit/codemirror-vim";

const vimStateOf = (view) => getCM(view)?.state?.vim;

const isPending = (vimState) => {
  const input = vimState.inputState;
  return Boolean(
    input.operator || input.keyBuffer.length || input.prefixRepeat.length || input.motionRepeat.length
  );
};

// Keys that leave the editor while vim is in normal mode with nothing pending.
const boundaryKeys = ({ onExit, multiline }) =>
  Prec.highest(
    EditorView.domEventHandlers({
      keydown(event, view) {
        const vimState = vimStateOf(view);
        if (!multiline && event.key === "Enter") {
          event.preventDefault();
          onExit("leave");
          return true;
        }
        if (!vimState || vimState.insertMode || vimState.visualMode || isPending(vimState)) return false;
        if (event.ctrlKey || event.metaKey || event.altKey) return false;
        const { doc, selection } = view.state;
        const line = doc.lineAt(selection.main.head).number;
        const exit =
          event.key === "Escape" ? "leave"
          : event.key === "j" && line === doc.lines ? "down"
          : event.key === "k" && line === 1 ? "up"
          : null;
        if (exit === null) return false;
        event.preventDefault();
        onExit(exit);
        return true;
      },
    })
  );

// Empty fields have nothing to do in normal mode, so they start in insert mode.
const insertWhenEmpty = EditorView.domEventHandlers({
  focus(_event, view) {
    if (view.state.doc.length === 0) {
      const cm = getCM(view);
      if (cm && !vimStateOf(view)?.insertMode) Vim.handleKey(cm, "i", "mapping");
    }
    return false;
  },
});

const gridTheme = EditorView.theme({
  "&": { backgroundColor: "transparent", color: "inherit", fontSize: "inherit" },
  "&.cm-focused": { outline: "1px solid var(--accent, currentColor)" },
  ".cm-content": { fontFamily: "inherit", padding: "0", caretColor: "currentColor" },
  ".cm-line": { padding: "0" },
  ".cm-scroller": { fontFamily: "inherit", lineHeight: "inherit" },
  ".cm-fat-cursor": { background: "var(--accent, currentColor) !important", color: "var(--bg, black) !important" },
  "&:not(.cm-focused) .cm-fat-cursor": { background: "none !important", outline: "none !important" },
});

export const mountEditorImpl = (parent, { initial, multiline, onChange, onExit, onBlur }) => {
  const view = new EditorView({
    parent,
    state: EditorState.create({
      doc: initial,
      extensions: [
        boundaryKeys({ onExit, multiline }),
        vim(),
        insertWhenEmpty,
        history(),
        drawSelection(),
        keymap.of([...defaultKeymap, ...historyKeymap]),
        multiline ? EditorView.lineWrapping : EditorState.transactionFilter.of((tr) => (tr.newDoc.lines > 1 ? [] : tr)),
        gridTheme,
        EditorView.updateListener.of((update) => {
          if (update.docChanged) onChange(update.state.doc.toString());
          if (update.focusChanged && !update.view.hasFocus) onBlur();
        }),
      ],
    }),
  });
  return view;
};

export const setValueImpl = (view, value) => {
  const current = view.state.doc.toString();
  if (current !== value) view.dispatch({ changes: { from: 0, to: current.length, insert: value } });
};

export const focusEditorImpl = (view) => view.focus();

export const destroyEditorImpl = (view) => view.destroy();
