import { flushSync } from "react-dom";

export const activeElementImpl = () => document.activeElement;

export const closestImpl = (selector, target) =>
  target instanceof Element ? target.closest(selector) : null;

export const querySelectorWithinImpl = (selector, element) => element.querySelector(selector);

export const querySelectorImpl = (selector) => document.querySelector(selector);

export const querySelectorAllImpl = (selector) => [...document.querySelectorAll(selector)];

export const attributeImpl = (name, element) => element.getAttribute(name);

export const isInputElementImpl = (target) => target instanceof HTMLInputElement;

export const focusElementImpl = (element) => {
  element.focus({ preventScroll: true });
  element.scrollIntoView({ block: "nearest", inline: "nearest" });
};

export const boundingRectImpl = (element) => {
  const { left, top, right, bottom } = element.getBoundingClientRect();
  return { left, top, right, bottom };
};

export const pressKeyImpl = (key, target) =>
  target.dispatchEvent(new KeyboardEvent("keydown", { key, bubbles: true, cancelable: true }));

const scrolls = (element) => {
  const overflow = getComputedStyle(element).overflowY;
  return (overflow === "auto" || overflow === "scroll") && element.scrollHeight > element.clientHeight;
};

export const scrollableWithinImpl = (element) =>
  (scrolls(element) ? element : [...element.querySelectorAll("*")].find(scrolls)) ?? null;

export const closestScrollableImpl = (element) => {
  for (let parent = element.parentElement; parent; parent = parent.parentElement)
    if (scrolls(parent)) return parent;
  return null;
};

export const scrollHalfPageImpl = (direction, element) => {
  const height = element ? element.clientHeight : window.innerHeight;
  (element ?? window).scrollBy({ top: direction * height / 2, behavior: "instant" });
};

export const cornerRadiusImpl = (element) => getComputedStyle(element).borderTopLeftRadius;

export const viewportImpl = () => ({ width: window.innerWidth, height: window.innerHeight });

export const flushSyncImpl = (effect) => flushSync(() => effect());

export const onDocumentKeydownImpl = (handler) => {
  document.addEventListener("keydown", handler, true);
  return () => document.removeEventListener("keydown", handler, true);
};
