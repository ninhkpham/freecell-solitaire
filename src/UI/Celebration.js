const STEP = 1000 / 60; // ms of movement between the copies that form a trail
const LANDING = 400; // lets the last card reach its foundation
const LAUNCH_EVERY = 13; // steps

export const celebrate = (done) => () => {
  if (matchMedia("(prefers-reduced-motion: reduce)").matches) return done();

  const width = innerWidth;
  const height = innerHeight;
  const scale = Math.min(devicePixelRatio || 1, 2);

  // The canvas also shields the page from clicks while the cards are flying.
  const canvas = document.createElement("canvas");
  canvas.className = "celebration";
  canvas.width = width * scale;
  canvas.height = height * scale;
  document.body.append(canvas);
  const ctx = canvas.getContext("2d");
  ctx.scale(scale, scale);

  // Kings first, going round the four foundations.
  const waiting = [...document.querySelectorAll(".card")].sort(
    (a, b) => b.style.zIndex - a.style.zIndex || a.offsetLeft - b.offsetLeft,
  );
  const launched = [];
  let flying = [];
  let steps = 0;
  let owed = 0;
  let frame = 0;
  let last = performance.now();
  const start = last + LANDING;

  const launch = () => {
    const card = waiting.shift();
    const { left, top, width: w, height: h } = card.getBoundingClientRect();
    const seconds = 1.6 + Math.random() * 2; // to cross the page
    const direction = Math.random() < 0.7 ? -1 : 1;
    flying.push({
      picture: paint(card, scale),
      x: left,
      y: top,
      w,
      h,
      vx: (direction * width) / seconds / 60,
      vy: -Math.random() * height * 0.006,
      bounce: 0.72 + Math.random() * 0.13,
    });
    card.style.visibility = "hidden";
    launched.push(card);
  };

  const advance = () => {
    if (waiting.length && steps++ % LAUNCH_EVERY === 0) launch();
    for (const c of flying) {
      c.vy += height * 0.0007;
      c.x += c.vx;
      c.y += c.vy;
      const floor = height - c.h;
      if (c.y > floor) {
        c.y = floor;
        c.vy *= -c.bounce;
      }
      ctx.drawImage(c.picture, c.x, c.y, c.w, c.h);
    }
    flying = flying.filter((c) => c.x > -c.w && c.x < width);
  };

  const run = (time) => {
    // After a pause, such as a hidden tab, carry on rather than catch up.
    if (time > start) owed += Math.min(time - last, 100);
    last = time;
    for (; owed >= STEP; owed -= STEP) advance();
    if (waiting.length || flying.length) frame = requestAnimationFrame(run);
    else finish();
  };

  const finish = () => {
    cancelAnimationFrame(frame);
    removeEventListener("keydown", onKey, true);
    canvas.removeEventListener("click", skip);
    for (const card of launched) card.style.visibility = "";
    canvas.classList.add("over");
    setTimeout(() => canvas.remove(), 500);
    done();
  };

  // Ignores the tail end of the double-click or key press that won the game.
  const skip = () => {
    if (performance.now() > start) finish();
  };

  const onKey = (event) => {
    if (event.ctrlKey || event.metaKey || event.altKey || event.key === "Shift") return;
    event.preventDefault();
    event.stopImmediatePropagation();
    if (!event.repeat) skip();
  };

  addEventListener("keydown", onKey, true);
  canvas.addEventListener("click", skip);
  frame = requestAnimationFrame(run);
};

// Copies a card from the page, whose corner labels are text, into a picture.
const paint = (card, scale) => {
  const box = card.getBoundingClientRect();
  const picture = document.createElement("canvas");
  picture.width = Math.ceil(box.width * scale);
  picture.height = Math.ceil(box.height * scale);
  const ctx = picture.getContext("2d");
  ctx.scale(picture.width / box.width, picture.height / box.height);

  const style = getComputedStyle(card);
  ctx.beginPath();
  ctx.roundRect(0.5, 0.5, box.width - 1, box.height - 1, parseFloat(style.borderRadius));
  ctx.fillStyle = style.backgroundColor;
  ctx.fill();
  ctx.strokeStyle = style.borderTopColor;
  ctx.stroke();
  ctx.drawImage(card.querySelector("img"), 1, 1, box.width - 2, box.height - 2);

  ctx.fillStyle = style.color;
  ctx.textAlign = "center";
  ctx.textBaseline = "middle";
  for (const corner of card.querySelectorAll(".corner")) {
    const { fontWeight, fontSize, fontFamily, letterSpacing } = getComputedStyle(corner);
    ctx.font = `${fontWeight} ${fontSize} ${fontFamily}`;
    ctx.letterSpacing = letterSpacing;
    for (const label of corner.children) {
      const at = label.getBoundingClientRect();
      ctx.save();
      ctx.translate((at.left + at.right) / 2 - box.left, (at.top + at.bottom) / 2 - box.top);
      if (corner.classList.contains("opposite")) ctx.rotate(Math.PI);
      ctx.fillText(label.textContent, 0, 0);
      ctx.restore();
    }
  }
  return picture;
};
