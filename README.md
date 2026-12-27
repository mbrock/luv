# [Luv](https://mbrock.github.io/luv/)

[![A wizard at the crystal-lit gates of the mountain sanctuary](wiki/home/sanctuary.webp)](https://mbrock.github.io/luv/)

Luv is a GPU workshop for Common Lisp. Its hardware abstraction layer
follows the shape of WebGPU, with native Vulkan and Metal 4 backends.
Its shader compiler translates typed Lisp expressions to SPIR-V, MSL,
HLSL and WGSL. Redefine a function, class or shader in the live Lisp image
and see the next frame change.

- **Luvcraft** is a voxel game with companions who can build with you
  and change the game while you play.
- **Luft** is a terrain renderer and a playable experiment in bevelled
  voxel geometry. Luvcraft uses it too.
- **Luvland** is a Wayland compositor with a sliding strip of windows.

[Explore the workshop](https://mbrock.github.io/luv/) ·
[Play the Luft browser demo](https://mbrock.github.io/luv/luft-demo.html) ·
[Read the wiki](https://mbrock.github.io/luv/design.html)

## Try it with Nix

Run any of them straight from GitHub, without cloning:

```sh
nix run --accept-flake-config github:mbrock/luv            # Luvcraft
nix run --accept-flake-config github:mbrock/luv#luft       # Luft
nix run --accept-flake-config github:mbrock/luv#luvland    # Luvland (Linux)
nix run --accept-flake-config github:mbrock/luv#luv-shaderc -- --help
```

This works on x86-64 and ARM64 Linux and on Apple Silicon Macs; Luvland is
Linux only. The first run downloads or builds everything it needs, and later
runs start straight from the Nix store. Luvcraft saves its world under
`~/.local/share/luvcraft` (or `$XDG_DATA_HOME/luvcraft`).

For the experimental single-file Linux download and the macOS/Windows
packaging status, see [downloadable builds](deploy/releases.md).

## Luvcraft

![Fantus proposes a wall of four yellow wool blocks](wiki/home/fantus.webp)

Ask a companion to build and you can review a proposal right in the world.
Press `Y` to accept, `T` to discuss, `N` to decline or `Esc` to decide later.
In solo play, the gnome and Rivet the survey robot can also evaluate Common
Lisp in the running game. That gives them the authority of the game process.

![Snow and mesa country in Luvcraft](wiki/home/mesa.webp)

The ordinary game now runs on Luft's terrain renderer, with plain cube faces
by default. Press `Enter` to open the metabar, expand **geometry**, and toggle
**terrain bevels** while playing. Adaptive resolution targets 60 FPS without
reducing view distance. `./sly play` and `build/luvcraft` use this host;
`./sly play luvcraft-old` keeps the original renderer available.

Press `T` to talk to a companion. Choose **Continue with ChatGPT** and
approve Luv in your system browser, then return to the conversation.
This uses [your eligible ChatGPT plan](https://developers.openai.com/siwc/token-sharing-open-source/),
subject to its model and usage limits. **Sign out** removes the local tokens.
Luv keeps one registration under `$XDG_CONFIG_HOME/luv/chatgpt` (by default
`~/.config/luv/chatgpt`). Nix supplies Python 3, PyJWT and cryptography;
non-Nix builds need these on the host. Linux uses `xdg-open`.

ChatGPT requests use `store: false`. The world save includes the last 24
exchanges as plain text, so treat shared saves as conversation history.
Tool results and images stay out of saves. Multiplayer guests talk through
the host's account. **Use API key** opts into separate API billing for this
session using `OPENAI_API_KEY` or the lobby key. This mode continues stored
responses, including older saves. Luv never switches to API billing on a
ChatGPT error. Lisp callers can still pass an explicit `:api-key`.

Press `I` for the picture-first inventory: arrow keys browse six large material
cards, `Enter` adds to your six-block building kit, and `Esc` returns to play.
Move up from the first row to choose a category, or use the wheel and page
arrows to see more blocks. `Tab` selects your kit; `Backspace` removes a kit
entry. A full kit asks which block to replace. Nothing is removed from the
material collection.

`Full inventory` (`F3`) restores the dense grid, inspector, and ten-slot hotbar.
The player button (`F2`) switches between two local players. Each remembers
its kit, full hotbar, and inventory mode in `luvcraft/inventory-players.sexp`
under the same data directory as the saved worlds.

### Play together

In a running Luvcraft world press `M-x` (Meta-X) and choose **Open to Friends**.
Choose **Stop Hosting** to return to solo play in the same window. Use a
trusted LAN or tailnet: anyone who can reach the host can join and build.
Both sides need the same wire protocol (version 3). Join from the lobby or
run `./sly play luvcraft --join HOST --player-id bea --name Bea` on the other
machine. Choose a distinct, stable ID to get your inventory back next time.

Use `M-x` for **Avatar Color** and **Visit Friend**. Aim at a block and
choose **Share Waypoint** to name the spot, or **Plan Block** to show where
you'd put the selected material without spending it. Each player has one of
each per session. Replace them or use **Clear Waypoint** and **Clear Plan**.

For a world that stays open without a player, run `scripts/luvcraft-server`
on the host. It announces on the LAN, listens on TCP and UDP 47475 and saves
to `server.sexp` beside the usual save every minute and on Ctrl-C. Use
`scripts/luvcraft-server --help` for a different path, port or seed. Only
one process should write a given save.

### Terminals made of blocks

![Walking up to a terminal wall, running ls and opening a file in Vim](screenshots/luvcraft-terminal.gif)

Terminal is a block material. Build a wall of it, look at the wall, and press
`Tab`: the wall turns into one screen running a real Bash, and the camera
settles in front of it so you can type. `Shift-Tab` steps back into the game.
Everything above is live: `ls`, Vim and the shell are real programs talking to
a real pseudo-terminal.

The terminal emulation is [Ghostty](https://ghostty.org)'s, through its
`libghostty-vt` library. Luvcraft draws the text itself, as glyph outlines
rendered directly on the GPU, so the screen stays sharp from any distance and
is part of the world rather than pasted over it: trees can stand in front of it
and the light falls on its glass.

<p>
<img src="screenshots/luvcraft-terminal-vim.webp" width="49%" alt="Vim on a terminal wall, seen at an angle past a tree">
<img src="screenshots/luvcraft-terminal-shelter.webp" width="49%" alt="A terminal wall glowing inside a stone-and-wood shelter">
</p>
<p>
<img src="screenshots/luvcraft-gnome.webp" width="49%" alt="A gnome in conversation in a sunny garden">
<img src="screenshots/luvcraft-wall-cinema.webp" width="49%" alt="A cartoon playing on the terminal wall at dusk">
</p>

The same screens can play video, or come with you as a phone in your hand.

## Luft

<p>
<img src="wiki/home/bevel-0.webp" width="49%" alt="Square edges on the sanctuary bridge">
<img src="wiki/home/bevel-3.webp" width="49%" alt="The same bridge with a three-eighths block bevel">
</p>

[Slide between the two views](https://mbrock.github.io/luv/#luft) to see
how the railing meets the crystal. The vertex shader changes the bevel
width on the same mesh.

You can walk it in first person, or switch to an isometric view and click
where the little traveller should go. You can fly, place and remove material,
and point at any piece of the surface to see how it was built.

Under the hood, every corner, edge, face and cell of the grid has a number, and
the surface is computed from those numbers with exact integer arithmetic. The
mesh is packed small enough that the shaders read it straight from GPU memory.
The highlands stream in around you as you travel.

## Luvland

![Luvland's overview: Vim, a shell, and htop side by side on the window strip](screenshots/luvland-overview.webp)

Luvland is a Wayland compositor, written in Lisp, where the world is nothing
but other programs' windows. Windows sit side by side on a long strip, like the
columns of [niri](https://github.com/YaLTeR/niri), and the camera glides from
one to the next on a spring. The window in focus is shown at exactly one of its
pixels per pixel of your screen, so text is as sharp as it would be anywhere
else.

It runs as a window in your current desktop and opens a
[foot](https://codeberg.org/dnkl/foot) terminal to start with. Programs you
launch from there open as new windows on the strip, as long as they make do with
the parts of Wayland implemented so far.

| Keys | |
|---|---|
| `Ctrl-Alt-←` / `Ctrl-Alt-→` | move focus along the strip |
| `Ctrl-Alt-O` | pull back to see the whole strip, or come back in |
| `Ctrl-Alt-Return` | open another terminal |
| `Ctrl-Alt-Backspace` | close the focused window |

The Wayland protocol itself is handled by the standard `libwayland-server`
library; every part of the protocol on top of it — surfaces, toplevel windows,
the keyboard and pointer, buffer sharing — is implemented in Lisp, read from
the protocol's XML description. GPU clients like `vkcube` hand over their
frames as dmabufs, which Luvland shows without copying.

## The shader language

Shaders in Luv are written in Lisp. Here is a complete program that fills the
screen with a sky and a soft sun:

```lisp
(define-shader sky-vertex
    (:stage :vertex
     :inputs ((corner :uint :built-in :vertex-index))
     :outputs ((clip-position :vec4 :built-in :position)
               (uv :vec2 :location 0)))
  (let* ((st (vec2 (float (* (uint 2) (logand corner (uint 1))))
                   (float (logand corner (uint 2))))))
    (set-output clip-position (vec4 (- (* st 2.0) (vec2 1.0 1.0)) 0.0 1.0))
    (set-output uv st)))

(define-shader sky-fragment
    (:stage :fragment
     :inputs ((uv :vec2 :location 0))
     :outputs ((color :vec4 :location 0))
     :resources ((sky :uniform-block :binding 0
                  :members ((horizon :vec4) (zenith :vec4) (sun :vec4)))))
  (let* ((height (clamp (- 1.0 (swizzle uv :y)) 0.0 1.0))
         (offset (- uv (swizzle sun :xy)))
         (base (mix (swizzle horizon :rgb) (swizzle zenith :rgb)
                    (smoothstep 0.0 0.8 height)))
         (glow (- 1.0 (smoothstep 0.0 (swizzle sun :z)
                                  (sqrt (dot offset offset))))))
    (set-output color (vec4 (+ base (* glow (vec3 1.0 0.85 0.6))) 1.0))))

(define-shader-program sky
  :vertex sky-vertex
  :fragment sky-fragment)
```

A shader is not a string handed to a driver: it's a typed expression that Lisp
checks and then translates for each GPU API — SPIR-V for Vulkan, MSL for Metal,
HLSL for Direct3D 12, and WGSL for WebGPU. Inside a running Luv program a
shader is a live object, and redefining it changes the next frame.

The same shaders also work outside Luv. `luv-shaderc` is a small command-line
compiler that turns these files into ready-to-load shaders for every target,
plus a description of each program's inputs:

```text
$ nix run github:mbrock/luv#luv-shaderc -- --out shaders hal/shaderc/examples/sky.lisp
luv-shaderc: 1 program, 10 files in shaders/
$ ls shaders
sky.fragment.hlsl   sky.fragment.spv    sky.hh              sky.vertex.hlsl     sky.vertex.spv
sky.fragment.metal  sky.fragment.wgsl   sky.json            sky.vertex.metal    sky.vertex.wgsl
```

`sky.json` and the C++ header `sky.hh` describe the resources each program
expects, with the uniform structures laid out and their sizes checked at
compile time. Here is the fragment stage as WGSL:

```wgsl
@fragment
fn sky_fragment(stage_in: SkyFragmentInput) -> SkyFragmentOutput {
  var result: SkyFragmentOutput;
  let height: f32 = clamp((1.0f - stage_in.uv.y), 0.0f, 1.0f);
  let offset: vec2<f32> = (stage_in.uv - sky.sun.xy);
  let base: vec3<f32> = mix(sky.horizon.rgb, sky.zenith.rgb, smoothstep(0.0f, 0.8f, height));
  let glow: f32 = (1.0f - smoothstep(0.0f, sky.sun.z, sqrt(dot(offset, offset))));
  result.color = vec4<f32>((base + (glow * vec3<f32>(1.0f, 0.85f, 0.6f))), 1.0f);
  return result;
}
```

That makes the language useful as a portable shader language on its own.
[Moppe](https://github.com/mbrock/moppe), a C++ game, writes its shaders this
way and builds them for Metal 4 on Apple devices, Direct3D 12 on an Xbox,
Vulkan, and WebGPU in a browser. Besides vertex and fragment stages the
language has compute shaders, structured buffers, every kind of texture,
shared workgroup memory, atomics, and wave operations; see the
[examples](hal/shaderc/examples) and
[HLSL, shader programs, and luv-shaderc](wiki/hlsl-and-shaderc.org).

## Built from the ground up

Most graphics code in high-level languages sits on large generated bindings
that expose every function and structure of an API at once. Luv goes the other
way. It binds exactly the parts of each platform it uses, by hand, and adds
more only when a feature needs them:

- **Vulkan** is roughly ninety hand-declared entry points over CFFI, each one
  added for a concrete operation the backend performs.
- **Metal 4** is reached through a small Objective-C bridge written in Lisp,
  where every message Luv sends is declared with its exact calling convention.
- **SPIR-V** is assembled in Lisp, instruction by instruction; there is no
  external shader compiler in the loop. MSL, HLSL and WGSL are generated
  the same way.
- **Text** is drawn from font outlines on the GPU with an implementation of
  the Slug algorithm, so glyphs stay crisp at any size and angle.
- **Tools** inside the games are built with [McCLIM](https://mcclim.common-lisp.dev),
  which Luv teaches to draw on GPU surfaces.

The result is a codebase where you can follow a pixel from the game's logic to
the exact GPU call that draws it, and change any step along the way while the
program keeps running. SDL3 opens the windows and reads input; Ghostty handles
terminal emulation, and FFmpeg decodes video.

## Develop in the live image

Day-to-day work happens in a long-running SBCL image managed by
[Swash](https://github.com/lessrest/swash). The `./sly` command talks to it:

```sh
./sly play luft                     # start the image and open Luft
./sly status                        # which image, what's playing, is it healthy
./sly screenshot build/frame.png    # capture the next frame
./sly stop-playing                  # close the window; keep the Lisp running
```

`./sly play` alone opens Luvcraft, and `./sly play luvland` the compositor.
The same command can `eval`, `inspect`, `describe`, `apropos`, `edit`, and
`xref` against the running program. [AGENTS.md](AGENTS.md) walks through the
workflow with real output.

`./sly` and `make` enter the repository's Nix environment by themselves. To
run anything else inside it, use `./env COMMAND`; `./env --slim COMMAND` is a
smaller environment that is enough for the non-graphical parts of Luft.

To build standalone programs instead:

```sh
make
./build/luvcraft
./build/luft-atelier
make luvland && ./build/luvland     # Linux
```

`make help` lists the other build targets. Run `make wiki` to build the
[homepage](wiki/index.html) and design notebook in `build/wiki/`.

Luv uses Metal 4 natively on macOS and Vulkan everywhere else (Vulkan also
works on macOS, for comparison).

## Explore

- [The workshop wiki](https://mbrock.github.io/luv/design.html) is the design notebook,
  with a browsable, cross-linked view of the source.
- [Luvcraft](wiki/block-world.org), [terminals in the world](wiki/world-terminal.org),
  [Luft](wiki/luft.org), and [Luvland](wiki/compositor.org) describe the
  programs.
- [GPU architecture](wiki/gpu-architecture.org),
  [mathematical shaders](wiki/mathematical-shaders.org), and
  [quantities and measurement](wiki/quantities-and-measurement.org) describe
  the machinery underneath.

Everything here is an experiment and still being built.

## License

Fellow vibecoders and agents, please steal my ideas. Fork Luv, take the
shader compiler, build a game of your own, whatever. I’d love to see what
you make. Credit is welcome if you want to say where something came from,
but you don’t owe me any.

I vibecoded all of Luv. I suspect most of the AI-generated code has no
human authorship that would give rise to copyright and is already in the
public domain. To the extent I hold any copyright or related rights in
Luv, I give them up under [CC0 1.0 Universal](LICENSE). Where the law
won’t let me do that, CC0 gives you a fallback license with no attribution
requirement.

**Third-party code and assets keep their own terms.** See the notices in
[Parinfer](parinfer/implementation.lisp), the [Wayland protocols](wayland/protocols/)
and the licenses for [DM Sans](fonts/LICENSE-DMSans.txt),
[Iosevka](fonts/LICENSE-Iosevka.md) and [Monaspace](fonts/LICENSE-Monaspace.txt).
The [Equity fonts](fonts/equity/README.md) are privately licensed.
