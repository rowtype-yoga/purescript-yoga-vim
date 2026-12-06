export const animateImpl = (element, keyframes, duration) =>
  element.animate(keyframes, { duration, easing: "cubic-bezier(0.2, 0.8, 0.2, 1)" });

export const prefersReducedMotion = () => window.matchMedia("(prefers-reduced-motion: reduce)").matches;
