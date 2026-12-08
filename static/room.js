import {
  h,
  colourFor,
  postJSON,
  savedName,
  joinRoom,
  savedToken,
  forgetToken,
  roomUrl,
} from "/common.js";

const $ = (id) => document.getElementById(id);
const roomId = new URLSearchParams(location.search).get("id");
if (!roomId) location.replace("/");

// ---------------------------------------------------------------------------
// State, all of it from the server: the welcome gives you your pid and the
// whole board, then each tick's state brings players, scores and new trail
// cells.

let me = null; // your pid
let world = null; // { width, height, headRadiusPx, players }
let room = null; // the latest state message
let socket = null;
let closed = false;

const clients = () => room?.clients ?? [];
const client = (pid) => clients().find((c) => c.pid === pid);
const nameOf = (pid) => client(pid)?.name ?? "Someone";
const slotOf = (pid) => client(pid)?.slot ?? 0;
const scoreOf = (pid) => (room?.score ?? []).find(([p]) => p === pid)?.[1];
const inMatch = () => room && room.phase !== "Waiting";

// ---------------------------------------------------------------------------
// Board. Trails are painted once onto an offscreen canvas as cells arrive;
// each frame copies it and draws the heads on top.

const SCALE = 2; // offscreen pixels per world unit
const canvas = $("canvas");
const ctx = canvas.getContext("2d");
let trails = document.createElement("canvas");
let tctx = trails.getContext("2d");

const resetTrails = () => {
  trails.width = (world?.width ?? 800) * SCALE;
  trails.height = (world?.height ?? 600) * SCALE;
  tctx = trails.getContext("2d");
};

const paintCells = (cells) => {
  if (!cells?.length) return;
  for (const [x, y, pid] of cells) {
    tctx.fillStyle = colourFor(slotOf(pid));
    tctx.fillRect(x * SCALE, y * SCALE, SCALE, SCALE);
  }
};

const fitCanvas = () => {
  const r = canvas.getBoundingClientRect();
  const dpr = window.devicePixelRatio || 1;
  const w = Math.round(r.width * dpr);
  const hgt = Math.round(r.height * dpr);
  if (canvas.width !== w || canvas.height !== hgt) {
    canvas.width = w;
    canvas.height = hgt;
  }
};

const drawHead = (p, k) => {
  const x = p.pos.px * k;
  const y = p.pos.py * k;
  const r = Math.max(5, (world.headRadiusPx ?? 2) * 2.5) * k;
  const colour = colourFor(slotOf(p.pid));
  const gapping = p.gap?.tag === "Gapping";
  ctx.save();
  ctx.translate(x, y);
  ctx.rotate(p.dir);
  if (!p.alive) {
    ctx.globalAlpha = 0.6;
    ctx.strokeStyle = colour;
    ctx.lineWidth = r * 0.45;
    ctx.beginPath();
    ctx.moveTo(-r, -r);
    ctx.lineTo(r, r);
    ctx.moveTo(-r, r);
    ctx.lineTo(r, -r);
    ctx.stroke();
  } else {
    ctx.shadowColor = colour;
    ctx.shadowBlur = r * 2.5;
    ctx.beginPath();
    ctx.arc(0, 0, r, 0, Math.PI * 2);
    if (gapping) {
      ctx.lineWidth = r * 0.4;
      ctx.strokeStyle = colour;
      ctx.stroke();
    } else {
      ctx.fillStyle = colour;
      ctx.fill();
    }
    ctx.shadowBlur = 0;
    // A notch pointing the way you're heading.
    ctx.fillStyle = "#15111f";
    ctx.beginPath();
    ctx.arc(r * 0.45, 0, r * 0.28, 0, Math.PI * 2);
    ctx.fill();
  }
  ctx.restore();
};

// Before each round, show who's who and where they're heading.
const drawLabel = (p, k) => {
  const x = p.pos.px * k;
  const y = p.pos.py * k;
  const colour = colourFor(slotOf(p.pid));
  const len = 34 * k;
  ctx.save();
  ctx.strokeStyle = colour;
  ctx.fillStyle = colour;
  ctx.lineWidth = 2.5 * k;
  ctx.setLineDash([5 * k, 5 * k]);
  ctx.beginPath();
  ctx.moveTo(x, y);
  ctx.lineTo(x + Math.cos(p.dir) * len, y + Math.sin(p.dir) * len);
  ctx.stroke();
  ctx.setLineDash([]);
  const label = p.pid === me ? "You" : nameOf(p.pid);
  const dpr = window.devicePixelRatio || 1;
  ctx.font = `700 ${Math.max(12 * dpr, 13 * k)}px system-ui, sans-serif`;
  ctx.textAlign = "center";
  ctx.fillText(label, x, y - 14 * k);
  ctx.restore();
};

const frame = () => {
  fitCanvas();
  ctx.clearRect(0, 0, canvas.width, canvas.height);
  if (world) {
    const k = canvas.width / world.width;
    ctx.imageSmoothingEnabled = true;
    ctx.drawImage(trails, 0, 0, canvas.width, canvas.height);
    // Between matches the last board stays up, faded, without its players.
    const players = room?.phase === "Waiting" ? [] : (world.players ?? []);
    if (room?.phase === "Countdown") players.forEach((p) => drawLabel(p, k));
    players.forEach((p) => drawHead(p, k));
  }
  requestAnimationFrame(frame);
};

// ---------------------------------------------------------------------------
// The text over the board, and the sidebar.

const overlay = (dim, ...children) => {
  const el = $("overlay");
  el.className = dim ? "overlay dim" : "overlay";
  el.replaceChildren(...(children.length ? [h("div", {}, children)] : []));
};

const who = (pid) =>
  h("span", { class: "who" }, [
    h("span", { class: "swatch", style: { background: colourFor(slotOf(pid)) } }),
    pid === me ? "You" : nameOf(pid),
  ]);

const renderOverlay = () => {
  if (!room) return overlay(true, h("div", { class: "title" }, "Connecting…"));
  const s = room.secondsLeft;
  switch (room.phase) {
    case "Waiting": {
      const n = clients().length;
      const ready = clients().filter((c) => c.ready).length;
      if (n < 2)
        return overlay(
          true,
          h("div", { class: "title" }, "Waiting for another player"),
          h("div", { class: "sub" }, "Send a friend the link to this room."),
        );
      return overlay(
        true,
        h("div", { class: "title" }, `${ready} of ${n} ready`),
        h("div", { class: "sub" }, "The match starts when everyone is ready."),
      );
    }
    case "Countdown":
      return overlay(
        false,
        h("div", { class: "big" }, String(s ?? "")),
        h("div", { class: "sub" }, `Round ${room.round}`),
      );
    case "Playing":
      return overlay(false);
    case "BetweenRounds": {
      const alive = (world?.players ?? []).filter((p) => p.alive);
      return overlay(
        true,
        h(
          "div",
          { class: "title" },
          alive.length === 1
            ? alive[0].pid === me
              ? "You win the round"
              : [who(alive[0].pid), " wins the round"]
            : "Nobody survives",
        ),
        h("div", { class: "sub" }, `Next round in ${s}`),
      );
    }
    case "Finished":
      return overlay(
        true,
        h(
          "div",
          { class: "title" },
          room.winner == null
            ? "Match over"
            : room.winner === me
              ? "You win the match!"
              : [who(room.winner), " wins the match!"],
        ),
        h("div", { class: "sub" }, `Back to the room in ${s}`),
      );
    default:
      return overlay(false);
  }
};

const renderSide = () => {
  if (!room) return;
  const target = room.target;
  const match = inMatch();
  const info = match
    ? [h("span", { class: "pill live" }, `Round ${room.round}`), h("span", { class: "pill" }, `First to ${target}, two clear`)]
    : [h("span", { class: "pill" }, `${clients().length} / 8 players`)];
  $("matchInfo").replaceChildren(...info);
  $("targetRule").textContent = target
    ? `First to ${target}, two points clear, wins.`
    : "First to 10 points per opponent, two points clear, wins.";

  const rows = [...clients()];
  if (match) rows.sort((a, b) => (scoreOf(b.pid) ?? -1) - (scoreOf(a.pid) ?? -1));
  else rows.sort((a, b) => a.slot - b.slot);
  $("players").replaceChildren(
    ...rows.map((c) => {
      const pts = scoreOf(c.pid);
      const playing = match && pts != null;
      const right = playing
        ? h("span", { class: "points" }, String(pts))
        : match
          ? h("span", { class: "state" }, "Next match")
          : h("span", { class: c.ready ? "state ready" : "state" }, c.ready ? "Ready" : "Not ready");
      const colour = colourFor(c.slot);
      return h("li", { class: playing || !match ? "player" : "player out" }, [
        h("span", { class: "swatch", style: { background: colour } }),
        h("span", { class: "name" }, [c.name, c.pid === me ? h("span", { class: "you" }, " (you)") : null]),
        right,
        playing && target
          ? h("span", { class: "bar" }, h("span", { style: { width: `${Math.min(100, (100 * pts) / target)}%`, background: colour } }))
          : null,
      ]);
    }),
  );

  const btn = $("ready");
  const mine = client(me);
  btn.hidden = match || !mine;
  if (mine) {
    btn.textContent = mine.ready ? "Not ready yet" : "I'm ready";
    btn.className = mine.ready ? "btn btn-big btn-quiet" : "btn btn-big btn-ready";
  }
};

let lastRender = "";
const render = () => {
  // Most ticks change nothing on the page; skip those.
  const key = JSON.stringify([room?.phase, room?.secondsLeft, room?.round, room?.score, room?.clients, room?.winner, (world?.players ?? []).map((p) => p.alive)]);
  if (key === lastRender) return;
  lastRender = key;
  renderOverlay();
  renderSide();
};

// ---------------------------------------------------------------------------
// Connection.

let token = savedToken(roomId);
let seq = 1;
let retries = 0;

const send = (turn) => {
  if (socket?.readyState !== WebSocket.OPEN || me == null) return;
  socket.send(JSON.stringify(["input", seq++, me, turn]));
};

const roomStillOpen = async () => {
  try {
    const rooms = await (await fetch("/rooms")).json();
    return rooms.some((r) => r.roomId === roomId);
  } catch {
    return true; // can't tell; keep trying
  }
};

const showClosed = () => {
  closed = true;
  forgetToken(roomId);
  $("room").hidden = true;
  $("joinForm").hidden = true;
  $("leave").hidden = true;
  $("closed").hidden = false;
};

const connect = () => {
  const proto = location.protocol === "https:" ? "wss:" : "ws:";
  socket = new WebSocket(`${proto}//${location.host}/ws/${roomId}/${token}`);
  socket.onmessage = (ev) => {
    const msg = JSON.parse(ev.data);
    if (msg[0] === "welcome") {
      retries = 0;
      me = msg[1];
      world = msg[2];
      resetTrails();
      // Colours need the room's slots, so the full board is painted with the
      // first state message.
      pendingBoard = world.trails;
      send(turn);
    } else if (msg[0] === "state") {
      room = msg[2];
      if (world) world.players = room.players;
      if (pendingBoard) {
        paintCells(pendingBoard);
        pendingBoard = null;
      }
      if (room.clear) resetTrails();
      paintCells(room.trailsAdd);
      render();
    }
  };
  socket.onclose = async () => {
    if (closed) return;
    retries++;
    if (retries > 2 && !(await roomStillOpen())) return showClosed();
    setTimeout(connect, Math.min(5000, 500 * retries));
  };
};
let pendingBoard = null;

const enterRoom = () => {
  $("joinForm").hidden = true;
  $("room").hidden = false;
  $("leave").hidden = false;
  $("shareUrl").value = location.origin + roomUrl(roomId);
  render();
  connect();
  requestAnimationFrame(frame);
};

// ---------------------------------------------------------------------------
// Steering: keys, or holding either half of the board. Turns hold until the
// next input, so only changes are sent (plus a resend now and then).

const keys = new Set();
const touches = new Map(); // pointerId -> "Left" | "Right"
let turn = "Straight";

const update = () => {
  const left = keys.has("ArrowLeft") || keys.has("KeyA") || [...touches.values()].includes("Left");
  const right = keys.has("ArrowRight") || keys.has("KeyD") || [...touches.values()].includes("Right");
  const next = left && !right ? "Left" : right && !left ? "Right" : "Straight";
  if (next !== turn) {
    turn = next;
    send(turn);
  }
};

const STEER = ["ArrowLeft", "ArrowRight", "KeyA", "KeyD"];
addEventListener("keydown", (e) => {
  if (!STEER.includes(e.code) || e.target instanceof HTMLInputElement) return;
  e.preventDefault();
  keys.add(e.code);
  update();
});
addEventListener("keyup", (e) => {
  keys.delete(e.code);
  update();
});
addEventListener("blur", () => {
  keys.clear();
  touches.clear();
  update();
});

const board = $("board");
board.addEventListener("pointerdown", (e) => {
  if (e.pointerType === "mouse") return;
  const r = board.getBoundingClientRect();
  touches.set(e.pointerId, e.clientX - r.left < r.width / 2 ? "Left" : "Right");
  board.setPointerCapture(e.pointerId);
  update();
});
for (const ev of ["pointerup", "pointercancel"]) {
  board.addEventListener(ev, (e) => {
    touches.delete(e.pointerId);
    update();
  });
}
setInterval(() => send(turn), 500);

// ---------------------------------------------------------------------------
// Buttons.

$("ready").addEventListener("click", () => {
  const mine = client(me);
  if (mine) postJSON(`/rooms/${roomId}/ready`, { token, ready: !mine.ready });
});

$("copy").addEventListener("click", async () => {
  try {
    await navigator.clipboard.writeText($("shareUrl").value);
    $("copy").textContent = "Copied";
  } catch {
    $("shareUrl").select();
  }
  setTimeout(() => ($("copy").textContent = "Copy"), 1500);
});

$("leave").addEventListener("click", () => {
  closed = true;
  forgetToken(roomId);
  socket?.close();
  location.href = "/";
});

$("joinForm").addEventListener("submit", async (e) => {
  e.preventDefault();
  const err = await joinRoom(roomId, $("joinName").value.trim() || "Guest");
  if (err === "That room has closed.") return showClosed();
  if (err) {
    $("joinError").textContent = err;
    $("joinError").hidden = false;
    return;
  }
  token = savedToken(roomId);
  enterRoom();
});

// ---------------------------------------------------------------------------
// Boot: straight in if you joined from the lobby (or reloaded), otherwise ask
// for your name first.

(async () => {
  const rooms = await fetch("/rooms").then((r) => r.json()).catch(() => []);
  const meta = rooms.find((r) => r.roomId === roomId);
  if (!meta) return showClosed();
  document.title = `${meta.name} · hurve`;
  $("roomTitle").textContent = meta.name;
  if (token) return enterRoom();
  $("joinTitle").textContent = `Join ${meta.name}`;
  $("joinName").value = savedName();
  $("joinForm").hidden = false;
  $("joinName").focus();
})();
