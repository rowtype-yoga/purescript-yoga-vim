# yoga-vim

Vim keys for React apps, in PureScript. Your app gets `j`/`k`, `dd`, `p`, `u`, `.`, a `SPC` menu, `f` jump hints and `?` help, and every text field has vim inside it too.

The idea: you don't need a TUI to get TUI ergonomics. Keep the keyboard, keep the fonts, keep the pictures.

```purescript
todos :: Unit -> JSX
todos = unsafePerformEffect do
  component "Todos" \_ -> React.do
    items /\ change /\ timeline <- useTimeline [ "milk", "eggs", "bread" ] update
    let globalMenu = menu [ group "f" "file" [ action "c" "clear all" (change (Remove items)) ] ]
    pure $ vimRoot { menu: globalMenu, timeline }
      [ vimList { id: ContainerId "todos", dispatch: onVim change }
          (items <#> \item -> vimItem { id: ItemId item, menu: mempty } [ text item ])
      ]
  where
  onVim change = match
    { delete: \ids -> change (Remove (ids <#> \(ItemId id) -> id))
    , yank: \_ -> pure unit
    , change: \_ -> pure unit
    , paste: \_ -> pure unit
    , activate: \_ -> pure unit
    }

data Change = Remove (Array String)

update :: Change -> Array String -> Array String
update (Remove gone) = Array.filter (\item -> not (Array.elem item gone))
```

That's a whole app. `j` and `k` move, `dd` deletes, `d2j` deletes three, `u` brings them back, `.` deletes again, `SPC f c` clears everything. The full file is [`demo/src/Demo/Minimal.purs`](demo/src/Demo/Minimal.purs).

## Try it

```sh
bun install
bun run demo
```

Then open http://localhost:4173 and press `?`.

## The pieces

| You write | You get |
|---|---|
| `vimRoot { menu, timeline } children` | The keyboard. Put it around your app once. |
| `vimList { id, dispatch } children` | Items stacked vertically. `j`, `k`, `gg`, `G` move between them. |
| `vimRow { id } children` | Things side by side. `h` and `l` move between them. |
| `vimItem { id, menu } children` | Something focusable. Its `menu` shows up under `SPC m`. |
| `vimTextField { value, onChange, onBlur, multiline, autoFocus }` | A text field with vim in it. |

Nest them however you like. A board is a `vimRow` of `vimList`s; `h` and `l` jump between columns and land on the closest card.

Focus is real DOM focus, so screen readers and `:focus` styles just work.

## Keys

| Keys | What happens |
|---|---|
| `j` `k` `h` `l`, arrows | move |
| `gg` `G` | first, last |
| `3j` | counts work everywhere |
| `dd` `3dd` `d2j` `dG` | delete |
| `yy` `p` | yank, paste after |
| `cc` `i` `Enter` | edit, open |
| `u` `Ctrl-r` | undo, redo |
| `.` | do the last change again, on whatever has focus now |
| `f` | label everything on screen, type a label to jump there |
| `SPC` | your menu |
| `SPC m` | the focused item's menu |
| `?` | all of this, plus your whole `SPC` tree |
| `Esc` | back to normal |

## Actions

vim doesn't touch your data. It tells you what the user meant, and you decide what that means for your app.

```purescript
type VimAction =
  ( delete :: Array ItemId
  , yank :: Array ItemId
  , change :: ItemId
  , paste :: ItemId
  , activate :: ItemId
  )
```

Each `vimList` gets its own `dispatch`, so `dd` in a list of cards and `dd` in a list of files can do completely different things. `delete` carries every item the motion covered, so `d2j` is one call with three ids.

## Menus

A `Menu` is a tree of keys. Menus merge by key and the right side wins, so you override defaults with `<>`:

```purescript
defaults <> menu [ action "s" "save" saveNow ]
```

Groups with the same key merge too, so two parts of your app can both add to `SPC b`.

- **`action key label effect`**: runs `effect`.
- **`group key label entries`**: opens a submenu.
- **`actionWithLabel`, `groupWithLabel`**: the same, with JSX labels instead of strings.

The global menu goes into `vimRoot`. Each item's menu goes into its `vimItem` and appears under `SPC m` while that item has focus.

## Undo

```purescript
document /\ change /\ timeline <- useTimeline initial update
```

`update :: change -> document -> document` is your reducer. Every `change` you call becomes a step `u` can go back to, and `timeline` goes into `vimRoot`. That's all you need for undo, redo and counts like `3u`.

Focus comes along. `u` puts focus back where it was before the change, and `Ctrl-r` puts it where you were when you undid it.

Only put things in the document that should be undoable. Which editor is open, what's in the yank register and whether the grid is showing don't belong there, or `u` would start reopening editors. Keep those in plain `useState`.

Don't want undo? Pass `noTimeline`.

## Text fields

`vimTextField` is CodeMirror with vim mode, and its edges are part of your app's navigation:

- **Getting in**: `i` on an item focuses the first field inside it. If there isn't one, your `dispatch` gets a `change` instead, so you can open an editor. An empty field starts in insert mode.
- **Getting out**: `Esc` in normal mode goes back to the item. In a single-line field, `Enter` also leaves.
- **Moving on**: `j` on the last line goes to the next item, `k` on the first line to the previous one.

The status line always tells you which vim has the keys: `NORMAL` for the app, `TEXT INSERT` / `TEXT NORMAL` / `TEXT VISUAL` for the field.

`onChange` fires on every keystroke and `onBlur` when you leave. If you call `change` from `onBlur` instead of `onChange`, a whole edit is one undo step instead of one per letter. The demo's `TitleEditor` does exactly that.

## Looks

The demo ships a character-grid theme in [`demo/grid.css`](demo/grid.css). Everything is JetBrains Mono on a fixed 9×24px cell, every box is a whole number of cells, and lines are drawn inside the cells so nothing ever drifts off the grid. Press `SPC t g` in the demo to see the grid.

It's only CSS. The library's elements carry `vim-item`, `vim-status`, `vim-which-key`, `vim-hint` and `vim-help` classes, so style them however you want.
