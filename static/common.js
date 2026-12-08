// Shared by the lobby and the room.

// Each player in a room has a slot (0-7) that picks their colour. All of
// them stand out on the dark board.
export const COLOURS = [
  "#f2c14e", // amber
  "#e86a92", // pink
  "#5bc0eb", // sky
  "#9bc53d", // green
  "#c49bff", // lavender
  "#ff8c42", // orange
  "#4ecdc4", // teal
  "#f4f1fa", // white
];
export const colourFor = (slot) => COLOURS[(slot ?? 0) % COLOURS.length];

// Tiny hyperscript.
export const h = (tag, props = {}, children = []) => {
  const el = document.createElement(tag);
  for (const [k, v] of Object.entries(props)) {
    if (v == null || v === false) continue;
    if (k === "class") el.className = v;
    else if (k === "style") Object.assign(el.style, v);
    else if (k.startsWith("on")) el.addEventListener(k.slice(2), v);
    else el.setAttribute(k, v === true ? "" : v);
  }
  for (const c of [].concat(children)) {
    if (c != null && c !== false) el.append(c);
  }
  return el;
};

export const postJSON = async (url, body) => {
  try {
    const res = await fetch(url, {
      method: "POST",
      headers: { "Content-Type": "application/json" },
      body: JSON.stringify(body),
    });
    const text = await res.text();
    let data = null;
    try {
      data = text ? JSON.parse(text) : null;
    } catch {}
    return { ok: res.ok, status: res.status, data };
  } catch {
    return { ok: false, status: 0, data: null };
  }
};

// Your name is remembered between visits.
const NAME_KEY = "hurve:name";
export const savedName = () => localStorage.getItem(NAME_KEY) ?? "";
export const saveName = (name) => localStorage.setItem(NAME_KEY, name);

// A room's join token lasts for this tab, so reloading keeps your seat and
// the room's address stays short enough to share.
const tokenKey = (roomId) => `hurve:token:${roomId}`;
export const savedToken = (roomId) => sessionStorage.getItem(tokenKey(roomId));
export const saveToken = (roomId, token) => sessionStorage.setItem(tokenKey(roomId), token);
export const forgetToken = (roomId) => sessionStorage.removeItem(tokenKey(roomId));

export const roomUrl = (roomId) => `/room.html?id=${encodeURIComponent(roomId)}`;

// Join a room as `name`, remembering the token. Returns an error message on
// failure.
export const joinRoom = async (roomId, name) => {
  saveName(name);
  const { ok, status, data } = await postJSON(`/rooms/${roomId}/join`, { displayName: name });
  if (ok && data?.token) {
    saveToken(roomId, data.token);
    return null;
  }
  if (status === 404) return "That room has closed.";
  if (status === 409) return "That room is full.";
  return "Couldn't join the room. Try again?";
};

export const phaseLabel = (phase) =>
  phase === "Waiting" || !phase ? "Waiting for players" : "Match in progress";
