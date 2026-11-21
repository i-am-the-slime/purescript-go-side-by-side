import { EditorState, StateEffect, StateField } from "@codemirror/state";
import { Decoration, EditorView, hoverTooltip, lineNumbers } from "@codemirror/view";
import { StreamLanguage, codeFolding, foldEffect, foldGutter } from "@codemirror/language";
import { haskell as haskellMode } from "@codemirror/legacy-modes/mode/haskell";
import { go as goMode } from "@codemirror/legacy-modes/mode/go";

const setMarks = StateEffect.define();

const marksField = StateField.define({
  create: () => Decoration.none,
  update(marks, transaction) {
    const replaced = transaction.effects.find(effect => effect.is(setMarks));
    return replaced ? replaced.value : marks.map(transaction.changes);
  },
  provide: field => EditorView.decorations.from(field),
});

export const haskell = StreamLanguage.define(haskellMode);
export const go = StreamLanguage.define(goMode);
export const readOnly = [EditorState.readOnly.of(true), EditorView.editable.of(false), EditorState.tabSize.of(4)];
export const lineMarks = marksField;
export const numbered = lineNumbers();

export const foldableHeaders = [
  codeFolding({
    preparePlaceholder: (state, range) => state.doc.lineAt(range.from).text,
    placeholderDOM: (view, onclick, firstLine) => {
      const placeholder = document.createElement("span");
      placeholder.className = "cm-foldPlaceholder header-fold";
      placeholder.title = "Show the imports";
      placeholder.textContent = firstLine + "  … imports";
      placeholder.onclick = onclick;
      return placeholder;
    },
  }),
  foldGutter(),
];

export const tooltipsImpl = lookup => hoverTooltip((view, pos) => {
  const line = view.state.doc.lineAt(pos);
  const tip = lookup(line.number, pos - line.from);
  if (tip === null) return null;
  return {
    pos: line.from + tip.from,
    end: line.from + tip.to,
    above: true,
    create: () => ({ dom: tipDom(tip) }),
  };
});

const tipDom = tip => {
  const dom = document.createElement("div");
  dom.className = "hover-info";
  if (tip.signature !== "") {
    const signature = document.createElement("pre");
    signature.className = "signature";
    signature.textContent = tip.signature;
    dom.append(signature);
  }
  if (tip.documentation !== "") {
    const documentation = document.createElement("div");
    documentation.className = "documentation";
    documentation.textContent = tip.documentation;
    dom.append(documentation);
  }
  for (const { severity, message } of tip.diagnostics) {
    const diagnostic = document.createElement("pre");
    diagnostic.className = "diagnostic " + severity;
    diagnostic.textContent = message;
    dom.append(diagnostic);
  }
  return dom;
};

export const markLinesImpl = (view, marks) => {
  const doc = view.state.doc;
  const ranges = marks
    .filter(mark => mark.line >= 1 && mark.line <= doc.lines)
    .map(mark => Decoration.line({ class: mark.className }).range(doc.line(mark.line).from));
  view.dispatch({ effects: setMarks.of(Decoration.set(ranges, true)) });
};

export const lineAtImpl = (view, x, y) =>
  view.state.doc.lineAt(view.posAtCoords({ x, y }, false)).number;

export const lineTopImpl = (view, line) =>
  view.lineBlockAt(view.state.doc.line(line).from).top;

export const scrollTopImpl = view => view.scrollDOM.scrollTop;

export const setScrollTopImpl = (view, top) => { view.scrollDOM.scrollTop = top; };

export const viewportHeightImpl = view => view.scrollDOM.clientHeight;

export const replaceDocumentImpl = (view, text, folds) => {
  view.dispatch({ changes: { from: 0, to: view.state.doc.length, insert: text }, effects: setMarks.of(Decoration.none) });
  const doc = view.state.doc;
  const ranges = folds.filter(fold => fold.from >= 1 && fold.to <= doc.lines && fold.from < fold.to);
  view.dispatch({ effects: ranges.map(fold => foldEffect.of({ from: doc.line(fold.from).from, to: doc.line(fold.to).to })) });
  view.scrollDOM.scrollTop = 0;
};
