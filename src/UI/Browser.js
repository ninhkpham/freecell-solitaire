export const every = (ms) => (run) => () => {
  setInterval(run, ms);
};

export const onVisibility = (run) => () => {
  document.addEventListener("visibilitychange", () => run(document.hidden)());
  window.addEventListener("pagehide", () => run(true)());
  window.addEventListener("pageshow", () => run(document.hidden)());
};

export const pileAt = (x) => (y) => () => {
  const pile = document.elementFromPoint(x, y)?.closest("[data-pile]");
  return pile ? Number(pile.dataset.pile) : null;
};

export const focusFirst = (selector) => () => {
  document.querySelector(selector)?.focus();
};

export const formatDate = (ms) =>
  new Date(ms).toLocaleString(undefined, { dateStyle: "medium", timeStyle: "short" });

let worker = null;
let busy = false;

export const cancelSolver = () => {
  if (busy) {
    worker.terminate();
    worker = null;
    busy = false;
  }
};

export const askSolver = (board) => (reply) => () => {
  cancelSolver();
  const finish = (value) => {
    busy = false;
    reply(value)();
  };
  try {
    worker ??= new Worker("worker.js");
    worker.onmessage = (event) => finish(event.data);
    worker.onerror = () => {
      worker = null;
      finish(null);
    };
    busy = true;
    worker.postMessage(board);
  } catch {
    worker = null;
    finish(null);
  }
};
