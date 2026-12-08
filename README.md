![hurve: steer your curve, leave a trail and outlast everyone](docs/banner.png)

# hurve

A multiplayer take on [Achtung, die Kurve!](https://en.wikipedia.org/wiki/Achtung,_die_Kurve!) (Curve Fever), written in Haskell. Make a room, send its link to your friends and outlast everyone. Each crash scores a point for everyone still going, and the first to the target, two points clear, wins.

**Play it at [hurve-fever.fly.dev](https://hurve-fever.fly.dev).**

<p>
  <img src="docs/game.png" alt="Three players mid-round, with the scoreboard beside the board" width="49%" />
  <img src="docs/lobby.png" alt="The lobby, with three open rooms" width="49%" />
</p>

## How to play

- Turn with <kbd>←</kbd> <kbd>→</kbd> or <kbd>A</kbd> <kbd>D</kbd>. On a phone, hold either half of the board.
- Steer clear of the walls and every trail, your own included. Every so often your trail leaves a gap you can slip through.
- Two to eight players. A match starts once everyone in the room is ready, and runs to 10 points per opponent, two clear.

## How it works

The server runs the game; browsers only draw it.

- [`Game.Engine`](app/Game/Engine.hs) steps the world: it moves each player, paints the cells their trail covers and checks for crashes.
- [`Game.Match`](app/Game/Match.hs) has the scoring rules, as pure functions with [tests](test/Spec.hs).
- [`Room.Runtime`](app/Room/Runtime.hs) runs each room at 60 ticks a second: waiting, countdown, playing, between rounds and match over. Players send their turns over a WebSocket and get the board whole when they connect, then just the cells painted each tick (about 35 KB/s).
- [`Lobby.Server`](app/Lobby/Server.hs) is a small Servant API for creating, listing and joining rooms. The lobby updates live over server-sent events.
- The pages in [`static/`](static) are plain HTML, CSS and JavaScript modules.

Rooms live in the server's memory, so it runs on one machine.

## Running it

With [Nix](https://nixos.org):

```sh
nix develop path:.   # GHC 9.14.2, cabal and fourmolu
cabal run hurve      # http://localhost:9160
cabal test
fourmolu -i app test
```

Without Nix, install GHC 9.14.2 and cabal 3.16 with [ghcup](https://www.haskell.org/ghcup/). `cabal.project.freeze` pins every dependency.

## Deploying

Pull requests are checked by CI (formatting, a `-Werror` build and the tests). Merging to `main` deploys to [Fly.io](https://fly.io) through [`deploy.yml`](.github/workflows/deploy.yml), once CI passes on the merged commit, and only when the app changed. To deploy by hand:

```sh
fly deploy --remote-only --ha=false
```
