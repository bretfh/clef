<h1 align="center">
  <img src="assets/clef.png" width="96" height="96" alt=""><br>
  Clef
</h1>

<p align="center"><strong>A live Common Lisp environment for your keyboard.</strong></p>

<p align="center">
  <a href="#try-clef">Try Clef</a> ·
  <a href="#change-a-binding-live">Live editing</a> ·
  <a href="examples/">Example keymaps</a> ·
  <a href="GUIDE.org">Full guide</a>
</p>

Tap <kbd>Space</kbd> to type a space. Hold it and <kbd>H</kbd> <kbd>J</kbd> <kbd>K</kbd> <kbd>L</kbd> become arrow keys. Let go and you're typing again.

Clef brings programmable keymaps to your desktop. Carry one Lisp file between keyboards, give each application its own shortcuts, and change a binding while the remapper keeps running.

<picture>
  <source media="(prefers-color-scheme: dark)" srcset="docs/clef-dark.png">
  <img src="docs/clef-light.png" alt="Clef's Navigation mode on a Keychron Q1. The inspector, event log and REPL all show H sending Left.">
</picture>

<p align="center">
  <em>One binding, three ways to see it. Click H, watch the event log, or ask the REPL.</em><br>
  <a href="docs/clef-light.png">Light</a> · <a href="docs/clef-dark.png">Dark</a>
</p>

## A mode under your thumb

Here's the heart of [travel.lisp](examples/travel.lisp). A mode only needs to describe the keys it changes. Everything else falls through to the next active map.

```lisp
(in-package #:clef-user)

(define-mode navigation "Hold Space for arrows, line ends and paging."
  (:h :left)  (:j :down) (:k :up)      (:l :right)
  (:a :home)  (:e :end)  (:u :page-up) (:d :page-down))

(define-key global-map :space
  (tap-hold :tap :space :hold (while-held 'navigation) :timeout 180))
```

A mode can also follow the focused application. In [editing.lisp](examples/editing.lisp), `C-x C-f` takes you to the Firefox address bar. Switch back to Emacs and the same sequence opens a file as usual.

```lisp
(define-mode firefox "Firefox navigation and tabs."
  ("C-x C-f" #+darwin "s-l" #-darwin "C-l")
  ("C-x k"   #+darwin "s-w" #-darwin "C-w"))

(activate-when 'firefox (application-p "firefox" "org.mozilla.firefox"))
```

The config is ordinary Common Lisp. Write a [function for home-row modifiers](examples/home-row.lisp), define a command that sends a sequence of keystrokes, or [implement a behavior with CLOS](examples/live.lisp). Each press gets its own state and timer.

## Try Clef

With [SBCL](https://www.sbcl.org/) installed, you can try the navigation map without giving Clef access to a keyboard. Configs execute Lisp, so use files you trust.

```sh
git clone https://github.com/bretfh/clef.git
cd clef
./clef check examples/travel.lisp
```

Now feed it a short gesture. The numbers are milliseconds.

```sh
echo '((0 :press :space) (200 :press :h) (230 :release :h) (260 :release :space))' |
  ./clef simulate examples/travel.lisp
```

The application would receive one left-arrow keystroke. Space stays out of the text.

```text
(200 :PRESS :LEFT)
(230 :RELEASE :LEFT)
```

### Use a keyboard

**Linux** · Run `./clef devices`, then substitute your keyboard's path below. Clef grabs that device exclusively and needs access to `/dev/uinput`. To stop, press **both Shift keys and Escape** on the same keyboard. Keep a second way to stop the process handy during your first run.

```sh
./clef run examples/travel.lisp /dev/input/by-id/YOUR-event-kbd
```

**macOS** · Run the Studio client with `./clef client`. To remap keys across applications, grant the remapper Accessibility and Input Monitoring access and start [Quartz](GUIDE.org#macos-quartz) in another terminal.

```sh
./clef run examples/travel.lisp
```

Press **Control + Option + Escape** to stop Quartz. For individual keyboards or physical Caps Lock remapping, see the [DriverKit bridge](GUIDE.org#macos-driverkit-bridge). Both capture paths still need physical testing on a Mac.

Automatic application modes use the Wayland foreign toplevel protocol on Linux and the foreground bundle ID on macOS. Try `./clef focus` to check what Clef sees.

## Change a binding live

The graphical client runs on Linux and macOS with [Lisp Graphics Environment](https://github.com/bretfh/lge). Follow LGE's setup instructions, then open a second terminal in the Clef directory under the same account. If you already have LGE, set `LGE` to its checkout directory and skip the clone.

```sh
git clone https://github.com/bretfh/lge.git ../lisp-game-engine-v2
./clef client
```

1. Select **Navigation** and click **H**. The inspector shows `:left`.
2. In the REPL, enter `(current-binding)`, then `(stage-key :home)`. The inspector shows the proposed edit.
3. Choose **Apply** and try <kbd>Space</kbd> + <kbd>H</kbd>. Clef waits for any held gesture to finish before switching maps.

Close the client and the remapper keeps running. Edits last for the session. Put the ones you like in your Lisp file to keep them across restarts.

<details>
<summary><strong>Connect from SLY or SLIME</strong></summary>

Run `ocicl install` in the Clef directory to install the optional servers. In the client REPL, click **Slynk** or **Swank**, or evaluate `(start-slynk)` or `(start-swank)`. The prompt prints the connection command, loopback address and port.

Once connected, try `(clef.repl:current-binding)` in your editor. You are in the client's Lisp image. Binding edits go through the same inspector and **Apply** step.

Local programs that connect can execute Lisp with the client's privileges. The listener is off by default. Use `(stop-server)` or the **Stop** button to disconnect.

</details>

---

[Run the checks with Dagger](GUIDE.org#continuous-integration) · [GitHub Actions](https://github.com/bretfh/clef/actions/workflows/ci.yml)

[The Clef guide](GUIDE.org) covers key sequences, chords, per-device input, live Lisp sessions, the event protocol and platform limits. Run `./clef --help` for the command list.
