export const serve = (answer) => () => {
  self.onmessage = (event) => self.postMessage(answer(event.data));
};
