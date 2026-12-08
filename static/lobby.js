import { h, postJSON, savedName, joinRoom, roomUrl, phaseLabel } from "/common.js";

const $ = (id) => document.getElementById(id);
const nameInput = $("name");
nameInput.value = savedName();

const showError = (msg) => {
  $("error").textContent = msg ?? "";
  $("error").hidden = !msg;
};

const enter = async (roomId) => {
  const err = await joinRoom(roomId, nameInput.value.trim() || "Guest");
  if (err) showError(err);
  else location.href = roomUrl(roomId);
};

$("create").addEventListener("submit", async (e) => {
  e.preventDefault();
  showError(null);
  const name = $("roomName").value.trim() || `${nameInput.value.trim() || "Guest"}'s room`;
  const { ok, data } = await postJSON("/rooms", { name, maxPlayers: 8, isPrivate: false });
  if (ok && data?.roomId) enter(data.roomId);
  else showError("Couldn't create a room. Try again?");
});

// Rooms, kept up to date by the lobby's event stream.
let rooms = new Map();

const render = () => {
  const list = [...rooms.values()];
  $("roomCount").textContent = list.length ? `${list.length} open` : "";
  $("rooms").replaceChildren(
    ...(list.length
      ? list.map((r) => {
          const full = r.players >= 8;
          const playing = r.phase && r.phase !== "Waiting";
          return h("article", { class: "card room-card" }, [
            h("h3", { title: r.name }, r.name || "Room"),
            h("div", { class: "meta" }, [
              h("span", { class: playing ? "pill live" : "pill" }, phaseLabel(r.phase)),
              h("span", { class: "muted" }, `${r.players} / 8 players`),
            ]),
            h(
              "button",
              { class: playing ? "btn btn-quiet" : "btn", disabled: full, onclick: () => enter(r.roomId) },
              full ? "Full" : playing ? "Join next match" : "Join",
            ),
          ]);
        })
      : [h("div", { class: "empty" }, "No rooms yet. Start one and send your friends the link.")]),
  );
};

const events = new EventSource("/rooms/sse");
events.addEventListener("snapshot", (e) => {
  rooms = new Map(JSON.parse(e.data).map((r) => [r.roomId, r]));
  render();
});
events.addEventListener("room", (e) => {
  const ev = JSON.parse(e.data);
  if (ev.type === "upsert") rooms.set(ev.roomId, { ...rooms.get(ev.roomId), ...ev });
  else if (ev.type === "removed") rooms.delete(ev.roomId);
  render();
});
render();
