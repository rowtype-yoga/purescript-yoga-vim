SOFTWARE

# Die Rückkehr der Tasten

Seit fast fünfzig Jahren tippen Programmierer `j`, wenn sie nach unten wollen. Eine kleine Bibliothek namens *yoga-vim* will diese Gewohnheit endlich dorthin bringen, wo heute alles stattfindet: in den Browser.

![yoga-vim im Browser: mit j und k durchs Board, Sprungetiketten mit f, das SPC-Menü, dd und u, ciw direkt ins Textfeld](docs/demo.webp)

Wer lieber selbst tippt, findet [das Board](https://rowtype-yoga.github.io/purescript-yoga-vim/), [dasselbe Board in ganz anderem Kleid](https://rowtype-yoga.github.io/purescript-yoga-vim/kanban), [die shadcn-Seite](https://rowtype-yoga.github.io/purescript-yoga-vim/shadcn) und [ein Reisetagebuch ganz ohne Raster](https://rowtype-yoga.github.io/purescript-yoga-vim/journal) im Browser. Dort zeigt `?` jede Taste, und `SPC s` wechselt die Seite.

---

Im Jahr 1976 saß ein Doktorand in Berkeley namens Bill Joy vor einem Terminal vom Typ ADM-3A und schrieb einen Texteditor. Das Gerät hatte keine Pfeiltasten. Dafür standen kleine Pfeile auf den Tasten H, J, K und L, und die Escape-Taste lag dort, wo heute der Tabulator liegt. Joy nannte sein Programm *vi*. Das Terminal ist längst verschwunden, die Tastatur hat sich verändert, Berkeley hat andere Sorgen. Geblieben ist eine Handbewegung: Wer heute in einem Rechenzentrum, einem Start-up oder einer Universität Code schreibt, drückt sehr wahrscheinlich `j`, um eine Zeile tiefer zu kommen. Er denkt dabei nicht mehr nach. Das ist der Punkt.

Man könnte diese Treue für Nostalgie halten, und mancher Spott über die Vim-Gemeinde, die ihre Konfigurationsdateien pflegt wie andere ihre Schrebergärten, ist berechtigt. Aber wer einmal gesehen hat, wie jemand mit `d2j` drei Zeilen löscht, ohne die Hände von der Grundreihe zu nehmen, versteht, dass es hier nicht um Gefühl geht. Es geht um Grammatik. Vim hat Verben (`d` für löschen, `y` für kopieren, `c` für ändern), es hat Bewegungen, die als Objekte dienen, und es hat Zahlen. Man spricht mit dem Programm, in ganzen, kurzen Sätzen.

Dass diese Sprache in den vergangenen Jahren eine erstaunliche Renaissance erlebt hat, liegt an einer Gattung, die man eigentlich für ausgestorben hielt: den TUIs, den Programmen, die im Terminal laufen und sich ganz mit der Tastatur bedienen lassen. Dateimanager, Git-Oberflächen, Mailprogramme, alle zurück im schwarzen Fenster. Ihre Anhänger loben die Geschwindigkeit, die Ruhe, die Abwesenheit der Maus. Was sie dabei stillschweigend in Kauf nehmen, ist eine Welt aus einer einzigen Schriftart, in einer einzigen Größe, ohne Bilder. Ein Raster aus Zeichen, wie 1976.

## Die These

*yoga-vim* beginnt mit einer einfachen Behauptung: Man muss sich nicht entscheiden. Die Ergonomie des Terminals lasse sich ins Web holen, ohne dessen Armut mitzunehmen. Eine Oberfläche könne `j` und `k` verstehen und trotzdem Fotos zeigen, Überschriften in einer anderen Schrift setzen, Dinge doppelt so groß darstellen, wenn sie wichtig sind.

Die Bibliothek ist in PureScript geschrieben, einer streng typisierten Sprache, die zu JavaScript übersetzt wird, und sie setzt auf React auf. Das klingt nach Fachjargon, und das ist es auch. Bemerkenswert ist eher, wie wenig man schreiben muss. Eine vollständige Einkaufsliste, in der man mit Vim-Befehlen navigiert, löscht, rückgängig macht und wiederholt, passt auf eine Bildschirmseite:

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
    , pasteBefore: \_ -> pure unit
    , activate: \_ -> pure unit
    }

data Change = Remove (Array String)

update :: Change -> Array String -> Array String
update (Remove gone) = Array.filter (\item -> not (Array.elem item gone))
```

Mit `j` und `k` wandert man durch die Liste. `dd` löscht einen Eintrag, `d2j` drei. `u` holt sie zurück, `.` löscht wieder. Wer die Leertaste drückt und dann `f` und `c`, leert die ganze Liste. Die Datei liegt im Projekt unter [`demo/src/Demo/Minimal.purs`](demo/src/Demo/Minimal.purs) und wird bei jedem Build mitübersetzt, sie lügt also nicht.

## Wer was entscheidet

Die vielleicht klügste Entscheidung der Bibliothek ist eine Zurückhaltung. Sie fasst die Daten der Anwendung nicht an. Drückt jemand `dd`, löscht *yoga-vim* nichts. Es meldet nur, was gemeint war: *Diese Einträge sollen weg.* Was »weg« bedeutet, entscheidet die Anwendung. In einer Aufgabenliste mag es Archivieren heißen, in einem Dateibrowser Papierkorb, in einem Kalender Absagen. Fünf solcher Absichten kennt die Bibliothek: löschen, kopieren, ändern, einfügen, öffnen. Jede Liste bekommt ihren eigenen Empfänger, sodass dasselbe `dd` an verschiedenen Stellen Verschiedenes tun kann.

Gebaut wird eine Oberfläche aus vier Bausteinen. `vimRoot` umschließt die Anwendung und übernimmt die Tastatur. `vimList` stapelt Dinge übereinander, durch die man mit `j` und `k` geht. `vimRow` stellt sie nebeneinander, für `h` und `l`. `vimItem` schließlich ist alles, was den Fokus bekommen kann. Verschachtelt ergibt das etwa ein Kanban-Board: eine Reihe aus Spalten, jede Spalte eine Liste aus Karten. Springt man mit `l` in die Nachbarspalte, landet man auf der Karte, die der vorherigen am nächsten liegt. Es ist eine Kleinigkeit, und man bemerkt sie erst, wenn sie fehlt.

Der Fokus ist dabei echter Browser-Fokus, kein aufgemaltes Kästchen. Screenreader und Stilregeln verstehen ihn ohne weiteres Zutun.

## Die Leertaste als Speisekarte

Wer Emacs-Varianten wie Spacemacs kennt, wird das nächste Element wiedererkennen. Ein Druck auf die Leertaste öffnet ein Menü, das am unteren Bildschirmrand erscheint und zeigt, welche Taste was bewirkt. Untermenüs öffnen weitere Ebenen. `SPC m` zeigt stets das Menü des Elements, das gerade den Fokus hat, die Karte, die Datei, den Termin.

Menüs lassen sich zusammenstecken wie Bausteine. Gleiche Tasten verschmelzen, und bei Konflikten gewinnt die rechte Seite. Mit einer einzigen Zeile überschreibt man also eine Voreinstellung:

```purescript
defaults <> menu [ action "s" "save" saveNow ]
```

Und wer sich nicht erinnert, drückt `?`. Dann steht alles auf dem Bildschirm, jede Bewegung, jede Aktion, der vollständige Baum aller Menüs. Die Hilfe ist nicht gepflegt, sie wird aus denselben Daten erzeugt, die auch die Tasten steuern. Sie kann gar nicht veralten.

Eine dritte Anleihe stammt von *Vimium*, einer Browsererweiterung. Drückt man `f`, erhält jedes sichtbare Element ein kleines Etikett aus ein, zwei Buchstaben. Tippt man sie, springt der Fokus dorthin. Eine Maus braucht man dafür nicht, man muss nur lesen können.

## Zeitreisen

Es gibt eine Taste, die in Vim mehr Vertrauen stiftet als alle anderen: `u`, für *undo*. Wer weiß, dass jeder Fehler umkehrbar ist, arbeitet schneller. *yoga-vim* nimmt das ernst. Die Anwendung beschreibt ihre Änderungen als kleine Ereignisse, und ein einziger Aufruf, `useTimeline`, macht daraus eine Zeitleiste:

```purescript
document /\ change /\ timeline <- useTimeline initial update
```

Technisch ist das schlicht. Jede Änderung legt eine Momentaufnahme des Dokuments ab, `u` kehrt zur vorherigen zurück, `Ctrl-r` geht wieder vorwärts, `3u` drei Schritte auf einmal. Feiner ist ein Detail, das man eher fühlt als sieht: Der Fokus reist mit. Nach dem Rückgängigmachen steht man dort, wo man vor der Änderung stand, und nicht irgendwo am Anfang der Liste.

Und dann ist da noch der Punkt. In Vim wiederholt `.` die letzte Änderung, und Kenner halten ihn für die eleganteste Taste der Tastatur. Hier tut er dasselbe: Wer eine Karte über das Menü in die Spalte »Erledigt« verschoben hat, geht zur nächsten Karte und drückt `.`, und sie folgt.

Eine Unterscheidung verlangt die Bibliothek allerdings von ihren Nutzern. Nicht alles gehört in die Zeitleiste. Welcher Editor gerade offen ist, was in der Zwischenablage liegt, ob Hilfslinien sichtbar sind: Das ist Zustand der Oberfläche, nicht des Dokuments. Würde man ihn mitspeichern, finge `u` an, Eingabefelder wieder zu öffnen. Wer keine Zeitleiste will, übergibt `noTimeline`.

## Zwei Vims in einem

Das schwierigste Problem verbirgt sich in den Textfeldern. Wer Vim gewohnt ist, will auch im Eingabefeld Vim, mit Normalmodus, Einfügemodus und allem, was dazugehört. Dann aber gibt es plötzlich zwei Vims: eines für die Anwendung, eines für den Text. Wem gehört die Escape-Taste?

*yoga-vim* löst das mit dem Editor CodeMirror und dessen Vim-Modus und vor allem mit Aufmerksamkeit für die Ränder. `i` oder `Enter` auf einem Element springt in dessen Textfeld. Und was die Anwendung nicht versteht, geht gleich ins Feld: `A` hängt hinten an, `ciw` ersetzt ein Wort, `x` löscht einen Buchstaben, ohne dass man vorher hineinspringen müsste. Ein leeres Feld beginnt gleich im Einfügemodus, weil man dort ohnehin schreiben will. Escape im Normalmodus führt zurück zur Anwendung, und nur Escape. Wer im Text `j` drückt, bleibt im Text, auch in der letzten Zeile; ein Feld, das man aus Versehen verlässt, wäre schlimmer als eines, das man bewusst verlassen muss. Die Statuszeile am unteren Rand verrät jederzeit, welches der beiden Vims gerade zuhört: `NORMAL` für die Anwendung, `TEXT INSERT` oder `TEXT NORMAL` für das Feld.

Zwischen Anwendung und Text liegt manchmal noch eine Ebene. Eine Karte mit Notizen ist ein Ding, wenn man das Board aufräumt, und mehrere, wenn man an ihr schreibt. *yoga-vim* macht daraus Ebenen, wie Zeilen in Absätzen: Auf dem Board zählen `j`, `3j`, `gg` und `dd` ganze Karten. `i` führt in die Karte hinein, dort gehen `j` und `k` über Titel und Notizen, und `dd` auf den Notizen löscht nur die Notizen. Noch ein `i`, und man ist im Text. Escape führt Schritt für Schritt wieder hinaus. Eine Liste, die in einem Element steht, sind dessen Teile; mehr muss man dafür nicht schreiben.

Ein kleiner Rat steckt noch darin. Wer seine Änderung erst beim Verlassen des Feldes einträgt und nicht bei jedem Tastendruck, macht später mit einem einzigen `u` die ganze Bearbeitung rückgängig statt eines einzelnen Buchstabens.

## Der Werkzeugkasten

Wer Terminalprogramme baut, greift heute gern zu Bubble Tea, einem Baukasten aus Go, der Listen, Tabellen, Formulare, Fortschrittsbalken und Rückfragen mitbringt. Die Architektur dahinter, ein Zustand, eine Funktion, die ihn ändert, eine Ansicht, die ihn zeigt, hat das Web längst; React und `useTimeline` sind genau das, mit einem Gedächtnis für `u` obendrauf. Was fehlte, waren die Teile.

Die kommen aus *shadcn*, der Komponentensammlung, die im Web gerade jeder benutzt, in ihrer PureScript-Fassung *yoga-shadcn*. Eine Tabelle, deren Zeilen man mit `j` und `k` abfährt und mit `dd` löscht. Reiter, zwischen denen `h` und `l` wechseln. Ein Formular, das einfach eine Liste von Feldern ist: `i` schreibt ins Textfeld, das Vim gleich mitbringt, `Enter` klappt ein Auswahlfeld auf, in dem `j` und `k` blättern, und hakt ein Kästchen an. Ein Protokoll, durch das `Ctrl-d` und `Ctrl-u` seitenweise scrollen. Jede dieser Komponenten ist ein paar Zeilen lang, denn die Bibliothek lässt jedes beliebige Element zum Vim-Element werden, eine Tabellenzeile ebenso wie einen Reiterknopf.

Zwei Dinge hat Bubble Tea, die ein Vim-Mensch erwartet, und beide stecken jetzt im Kern. `/` filtert die Liste, in der man steht, während man tippt, mit Groß- und Kleinschreibung wie in Vim: Wer klein schreibt, findet beides. `Enter` behält den Filter, Escape hebt ihn auf, und solange er gilt, sehen `j`, `k` und `dd` nur, was übrig ist. Und wer vor dem Löschen fragen will, stellt die Frage in die Statuszeile: »delete v2.3.1? y/n«. Der Fokus bleibt dabei, wo er ist, damit ein bestätigtes `dd` genau dort landet, wo ein unbestätigtes gelandet wäre.

Bleibt die Frage, wie sich das anfühlt. Wechselt der Modus, hüpft das Etikett in der Statuszeile kurz. Verschwinden Einträge, setzt sich die Liste mit einem kleinen Ruck. Und auf eine Taste, die nichts bedeutet, schüttelt die Statuszeile den Kopf. Es wackelt nie die ganze Seite, nur das, worum es geht, und wer in seinem Betriebssystem um weniger Bewegung gebeten hat, bekommt gar keine.

## Das Raster

Am Ende ist es eine Frage der Form. Die Beispielanwendung trägt ein Design, das dem Terminal eine Verbeugung macht. Alles sitzt auf einem unsichtbaren Raster aus Zellen von neun mal vierundzwanzig Pixeln, gesetzt in der JetBrains Mono. Jeder Abstand ist eine ganze Zahl von Zellen, Etiketten haben keinen Innenabstand, und wo andere einen Rahmen ziehen würden, liegt eine Farbfläche, damit nichts um ein Pixel verrutscht. Fortschrittsbalken und Spinner sind Schrift, ein Häkchen ist `[x]`, ein Schalter `● on`, und eine Auswahlliste klappt nicht als Kärtchen mit Schatten auf, sondern als schlichte Liste mit einem `>` davor. Die Farben borgt sie sich bei den Terminalprogrammen von Charm: Rosa für den Fokus, Violett für Etiketten, Mint für gute Nachrichten. Wer in der Demo `SPC t g` drückt, sieht das Raster. Und der getönte Block, der das fokussierte Element markiert, springt nicht, er fliegt: Jede seiner vier Ecken hängt an einer eigenen Feder, die vorderen kommen früher an als die hinteren, sodass er sich auf dem Weg streckt und am Ziel zusammenzieht, wie der Cursor im Editor Neovide. Nur eines hätte kein Terminal je gekonnt: Mitten im Raster liegt ein Foto, auf ganze Zeilen zugeschnitten. Es ist das Terminal, wie es hätte aussehen können, wenn man ihm erlaubt hätte, erwachsen zu werden.

Das Design ist nur ein Stylesheet ([`demo/grid.css`](demo/grid.css)) und keine Pflicht. Die Elemente der Bibliothek tragen Klassen wie `vim-item`, `vim-status`, `vim-which-key`, `vim-hint` und `vim-help`, und jeder darf sie gestalten, wie er mag. Wie wenig Pflicht, zeigt [das Kanban](https://rowtype-yoga.github.io/purescript-yoga-vim/kanban): Es ist Zeichen für Zeichen derselbe Code wie das Board, nur mit [`demo/kanban.css`](demo/kanban.css) statt des Rasters, mit Proportionalschrift, Glas und weißen Karten, und der fliegende Block wird dort zu einem leuchtenden Rand.

Ob die Welt eine weitere Art braucht, Listen zu bedienen, wird sie selbst entscheiden. Aber es hat etwas Versöhnliches, dass eine Handbewegung von einem Terminal aus dem Jahr 1976 hier einen Ort findet, an dem es Bilder gibt.

---

### Zum Einbauen

```sh
spago install yoga-vim
bun add react-dom @codemirror/state @codemirror/view @codemirror/commands @replit/codemirror-vim
```

### Zum Ausprobieren auf dem eigenen Rechner

```sh
bun install
bun run demo
```

Dann http://localhost:4173 öffnen und `?` drücken. Die shadcn-Seite liegt unter http://localhost:4173/shadcn.

### Die Tasten

| Tasten | Wirkung |
|---|---|
| `j` `k` `h` `l`, Pfeiltasten | bewegen |
| `gg` `G` | zum Anfang, zum Ende |
| `3j` | Zahlen gehen überall |
| `dd` `3dd` `d2j` `dG` | löschen |
| `yy` `p` `P` | kopieren, dahinter oder davor einfügen |
| `cc` | bearbeiten |
| `i` `Enter` | hinein: in die Teile eines Elements, ins Textfeld, oder öffnen und drücken |
| `A` `ciw` `x` … | gehen ins Textfeld des Elements |
| `u` `Ctrl-r` | rückgängig, wiederholen |
| `.` | letzte Änderung noch einmal, dort, wo der Fokus jetzt ist |
| `f` | Etiketten auf alles, Buchstaben tippen, hinspringen |
| `/` | die Liste filtern, `Enter` behält, `Esc` hebt auf |
| `Ctrl-d` `Ctrl-u` | eine halbe Seite weiter, zurück |
| `y` `n` | Rückfragen beantworten |
| `SPC` | das eigene Menü |
| `SPC m` | das Menü des fokussierten Elements |
| `?` | alles hier, dazu der ganze Menübaum |
| `Esc` | eine Ebene zurück: aus dem Feld zum Teil, vom Teil zum Element |

### Die Bausteine

| Man schreibt | Man bekommt |
|---|---|
| `vimRoot { menu, timeline } children` | die Tastatur, einmal um die ganze Anwendung |
| `vimList { id, dispatch } children` | Untereinander, `j` `k` `gg` `G` |
| `vimRow { id } children` | Nebeneinander, `h` `l` |
| `vimItem { id, menu } children` | etwas Fokussierbares, dessen `menu` unter `SPC m` erscheint |
| `vimTextField { value, onChange, onBlur, multiline, autoFocus, placeholder }` | ein Textfeld mit Vim darin |
| `vimListWith`, `vimRowWith`, `vimItemWith` | dasselbe, aber man zeichnet das Element selbst, etwa eine Tabellenzeile |
| `vimConfirm { question, yes, no }` | eine Ja-Nein-Frage in der Statuszeile, solange es gezeichnet wird |
| `ShadCN.Vim.Table`, `.Tabs`, `.Form` aus *yoga-shadcn* | Tabellen, Reiter, Textfeld, Auswahl, Kästchen und Schalter, mit Vim |
| `useTimeline initial update` | Dokument, Änderungsfunktion und Zeitleiste für `u`, `Ctrl-r` und `.` |
| `menu`, `action`, `group`, `actionWithLabel`, `groupWithLabel` | Menüs, die sich mit `<>` zusammenstecken lassen |
