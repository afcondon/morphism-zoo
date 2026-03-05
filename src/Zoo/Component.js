export const scrollToTop = () => window.scrollTo(0, 0);

export const pushState = (page) => (view) => () => {
  window.history.pushState({ page, view }, "");
};

export const onPopState = (cb) => () => {
  window.addEventListener("popstate", (e) => {
    if (e.state && typeof e.state.page === "number") {
      cb(e.state.page)(e.state.view)();
    }
  });
};
