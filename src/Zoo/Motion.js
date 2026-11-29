// Whether the reader has asked the system for reduced motion.
export const prefersReducedMotionImpl = () =>
  typeof window !== "undefined" && typeof window.matchMedia === "function"
    ? window.matchMedia("(prefers-reduced-motion: reduce)").matches
    : false;
