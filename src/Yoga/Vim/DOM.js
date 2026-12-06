import { flushSync } from "react-dom";

const itemSelector = "[data-vim-item]";
const editableSelector = "input, textarea, select, [contenteditable=''], [contenteditable='true'], .cm-editor";

export const focusedItemIdImpl = () => {
  const item = document.activeElement?.closest?.(itemSelector);
  return item ? item.getAttribute("data-vim-item") : null;
};

export const isTypingTargetImpl = (target) =>
  target instanceof Element && target.closest(editableSelector) !== null;

export const closestItemImpl = (target) =>
  target instanceof Element ? target.closest(itemSelector) : null;

export const firstEditableWithinImpl = (element) =>
  element.querySelector("input, textarea, select, [contenteditable='true'], .cm-content");

export const focusElementImpl = (element) => {
  element.focus({ preventScroll: true });
  element.scrollIntoView({ block: "nearest", inline: "nearest" });
};

export const isConnectedImpl = (element) => element.isConnected;

export const sortInDocumentOrderImpl = (elementOf, values) =>
  [...values].sort((a, b) =>
    elementOf(a).compareDocumentPosition(elementOf(b)) & Node.DOCUMENT_POSITION_FOLLOWING ? -1 : 1
  );

export const visibleRectImpl = (element) => {
  const rect = element.getBoundingClientRect();
  const visible = rect.bottom > 0 && rect.right > 0 && rect.top < window.innerHeight && rect.left < window.innerWidth;
  return visible ? { left: rect.left, top: rect.top } : null;
};

export const flushSyncImpl = (effect) => flushSync(effect);

export const onDocumentKeydownImpl = (handler) => {
  const listener = (event) => handler(event);
  document.addEventListener("keydown", listener, true);
  return () => document.removeEventListener("keydown", listener, true);
};

export const isSingleLineInputImpl = (target) => target instanceof HTMLInputElement;

export const isInsideCodeMirrorImpl = (target) =>
  target instanceof Element && target.closest(".cm-editor") !== null;
