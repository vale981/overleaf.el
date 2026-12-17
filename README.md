# Overleaf.el

<img src="./assets/overleaf-el-logo.svg" align="right" style="height: 150px;">

<!-- MELPA badge image. -->
[![MELPA](https://melpa.org/packages/overleaf-badge.svg)](https://melpa.org/#/overleaf)

This package provides `overleaf-mode` that allows to
live-edit $\LaTeX{}$ files on [overleaf](https://github.com/overleaf/overleaf), together with collaborators. Changes made offline are merged when you reconnect, with `ediff` for changes that overlap.

_Note that active development happens on the `dev` branch._ Changes are rebased into `main` if they're unlikely to break things too badly. If you want to use the most "stable" version, the tagged versions (c.f. MELPA stable) are the place to go.

## Tests

The ERT suite covers concurrent edit convergence, pending and in-flight
operations, merge-hook replay, protocol parsing, undo, backups, and a local
WebSocket roundtrip.  `test/overleaf-sim-tests.el` additionally runs randomized
sessions of several clients against a model of Overleaf's server (UTF-16
positions, insert sanitization, hash checks) and loads the main suite too. With the package dependencies installed, run from this
checkout:

```sh
emacs -Q --batch --eval '(progn (require (quote package)) (package-initialize))' \
  -L . -l test/overleaf-sim-tests.el -l test/overleaf-workspace-tests.el \
  -f ert-run-tests-batch-and-exit
```

These tests do not authenticate or modify any Overleaf projects.

`test/overleaf-live-tests.el` runs real clients against an Overleaf instance
and is skipped unless `OVERLEAF_TEST_URL`, `OVERLEAF_TEST_COOKIES` (the Cookie
header of a logged-in session), `OVERLEAF_TEST_PROJECT` and `OVERLEAF_TEST_DOC`
are set.  It edits that document and restores its text afterwards, so point it
at a scratch project:

```sh
OVERLEAF_TEST_URL=https://overleaf.example.org OVERLEAF_TEST_COOKIES='overleaf.sid=...' \
OVERLEAF_TEST_PROJECT=... OVERLEAF_TEST_DOC=... \
emacs -Q --batch --eval '(progn (require (quote package)) (package-initialize))' \
  -L . -l test/overleaf-live-tests.el -f ert-run-tests-batch-and-exit
```

## Demo
![demo](assets/demo.gif)

## Installation
To use this package, you can clone the repo, make it available in you
load path and `(require 'overleaf)`. You can also use
`use-package`:
```elisp
  (use-package overleaf
    :custom
    (overleaf-use-nerdfont t "Use nerd-font icons for the modeline.")
    :config
    ;; Example: load/save cookies from GPG encrypted file.
    ;;          (remove the .gpg extension to save unencrypted)
    (let ((cookie-file "/home/user/.overleaf-cookies.gpg"))
      (setq overleaf-save-cookies
            (overleaf-save-cookies-to-file cookie-file))
      (setq overleaf-cookies
            (overleaf-read-cookies-from-file cookie-file)))

    ;; Example: load cookies from firefox
    (setq overleaf-cookies
          (overleaf-read-cookies-from-firefox :profile "[YOUR PROFILE].default")))
```

## Setting Up
### Getting the Session Cookies
First, there are the session cookies which can be obtained either
through executing the command `M-x overleaf-login` or `M-x
overleaf-login-via-browser`, reading the Firefox cookie database or
through the developer tools in your favorite browser.

#### `overleaf-login`
The simplest option, provided the Overleaf instance you're using
doesn't have bot-protection on its login form: `M-x overleaf-login`
logs in directly over HTTP (no browser or `geckodriver` required),
prompting for your email and password. The cookies are kept across
sessions as described for `overleaf-login-via-browser` below.

This works for self-hosted Overleaf instances, whose login form is
typically a plain POST. The public overleaf.com site requires solving
a reCAPTCHA challenge on login, which can't be done over a plain HTTP
request; when `overleaf-login` detects that, it offers to fall back to
`overleaf-login-via-browser` for you.

#### `overleaf-login-via-browser`
This drives a real, visible browser via WebDriver so you can complete
login yourself, including anything `overleaf-login` can't handle on
its own: a CAPTCHA, SSO, or two-factor authentication.

It can drive either Firefox (via [geckodriver](https://github.com/mozilla/geckodriver), the default) or Chrome/Chromium
(via `chromedriver`); set `overleaf-webdriver-browser` to `chrome` to
use the latter. Either way, the corresponding driver must be installed
and on your `exec-path`.

By default, logins reuse a profile created automatically under
`user-emacs-directory` (one per browser, so switching
`overleaf-webdriver-browser` doesn't mix the two), so browser
extensions you install there -- e.g. a password manager -- stay
installed and signed in across invocations with no setup. Set
`overleaf-webdriver-profile-directory` to nil instead for a fresh,
empty profile every time, or to a directory of your own choosing.
Either way, this must be a profile dedicated to this purpose, not the
one your regular browser is currently using -- Firefox and Chrome both
refuse to run two instances against the same profile at once.

Both login commands keep the cookies across Emacs sessions, in
`overleaf-cookie-file` (`overleaf-cookies.eld` in your
`user-emacs-directory`), readable only by you. To have it encrypted,
give it a name ending in `.gpg`:
```elisp
  (setq overleaf-cookie-file (locate-user-emacs-file "overleaf-cookies.eld.gpg"))
```
Set it to `nil` to keep the cookies for the current session only.

For other ways of storing them, set `overleaf-save-cookies` to a
function that receives a string containing the cookies and stores it,
and `overleaf-cookies` to a function that returns them, for example:
```elisp
  (let ((cookie-file "/home/user/.overleaf-cookies.gpg"))
      (setq overleaf-save-cookies
            (overleaf-save-cookies-to-file cookie-file))
      (setq overleaf-cookies
            (overleaf-read-cookies-from-file cookie-file)))
```

`overleaf-authenticate` is kept as an obsolete alias for
`overleaf-login-via-browser`, for anyone with it bound to a key or
referenced elsewhere.

#### Firefox
Locate your Firefox profile folder and set:
```emacs-lisp
(setq overleaf-cookies
      (overleaf-read-cookies-from-firefox
       [optional: :firefox-folder "<firefox-folder>"]
       [optional: :profile "<profile>"]))
```
This assumes that you're logged into overleaf in this Firefox profile.
On GNU/Linux, the default `<firefox-folder>` is typically `/home/user/.mozilla/firefox/`.
On macOS, `<firefox-folder>` is typically `/Users/user/Library/Application Support/Firefox`.

**It is recommended that no Firefox instance using this profile is running while
`overleaf.el` is accessing the cookie database. The cookies usually tend to be evicted from the database while Firefox is running and will only be put back upon closure.**

#### Manual
If the above doesn't work for you, simply open the overleaf document
you want to edit and enable network monitoring. Select any request
made to the overleaf domain and get the contents of the `Cookie` request
header. It should have contents like:
```text
  overleaf_session2=[redacted]
```

Then set `overleaf-cookies` to the cookies string
```elisp
  (setq overleaf-cookies
        (("[overleaf domain (e.g. overleaf.com)]" "overleaf_session2=[session]" [expiry unix time])))
```
or store the cookies by any means you'd like (see above) and set
`overleaf-cookies` to a function that returns the cookie string. The
domain can be given at any level of specificity, from the full host
(e.g. `www.overleaf.com`) down to just the registrable domain
(e.g. `overleaf.com`) — all levels are tried when looking up the
cookies.


## Usage
If the cookies are set, calling `overleaf-connect` will prompt you for a
project and file to connect to if the buffer has never been connected to overleaf.
If you want to reconnect the same buffer forcibly to another overleaf document, use `overleaf-find-file`.

If this buffer hasn't been associated
with an overleaf connection before (i.e.
the `document-id` and `project-id` aren't set), use `M-x overleaf-find-file`
to select a project and file.

The default overleaf instance can be customized by changing the `overleaf-default-url`
variable.

Calling `overleaf-toggle-track-changes` toggles whether the edits made
in emacs will tracked (highlighted) by overleaf.

Calling `overleaf-disconnect` disconnects the current buffer from overleaf.

The modeline will indicate the connection status, as well as the
number of changes that have yet to be synced to overleaf and whether the track-changes feature is enabled: `(O: <connection status>, <number of changes>, <track changes status>)`.

Calling `overleaf-toggle-auto-save` toggles auto-saving the buffer whenever a consistent state with overleaf is reached.

With `overleaf-goto-cursor` one can jump to the cursor of another user.

Calling `overleaf-browse-project` opens a browser window with the current project.

### Network interruptions

Connections negotiate asynchronously. After a network interruption or laptop
sleep, reconnect attempts back off from 1 second to at most 60 seconds. The
modeline shows `retry` while waiting and `...` while connecting. Use
`overleaf-disconnect` to cancel retries or `overleaf-connect` to retry immediately.
Expired cookies and non-retryable HTTP access errors require login/access to be
fixed before reconnecting.

Pending edits survive failed attempts. Editing is possible while waiting for a
retry; the document is temporarily read-only during connection negotiation and
download. On reconnecting, the buffer rejoins from the last version it saw and
merges whatever others changed meanwhile underneath your pending edits, without
a prompt. If the server no longer keeps that much history, the difference to
the current text is merged instead.

### Nicer modeline icons
If you have a font with nerd-font symbol support you can set:
```emacs-lisp
    (setopt overleaf-use-nerdfont t)
```


### Conflict Resolution and 3-Way Merging
When you open a file whose text differs from Overleaf's, `overleaf.el` merges the
two using an "ancestor": the Overleaf version saved when the buffer was last
disconnected. A file unchanged since then simply takes Overleaf's version;
changes on both sides that don't overlap are merged with `diff3` and your part
is sent to Overleaf. Only overlapping changes prompt you to "Resolve conflicts
with ediff?". For unnamed documents, local text is retained in a separate
`*overleaf-local-backup*` buffer even if the Ediff prompt is declined.

The location of these ancestor backups can be customized via the `overleaf-ancestor-location` variable:
- `'local` (Default): Saves a hidden file in the same directory as the document (e.g., `.filename.overleaf-ancestor`).
- `'centralized`: Saves all ancestor backups in a dedicated directory at `/home/user/.emacs.d/overleaf-ancestors/`.


### Workspaces
A workspace mirrors a whole Overleaf project, including figures and other
binary files, in a local directory:

```emacs-lisp
(require 'overleaf-workspace)
(overleaf-workspace-mode 1)
```

- `overleaf-workspace-clone` downloads a project into a directory.
- With `overleaf-workspace-mode`, opening one of its documents connects it live
  (no file-local variables are written), and while any document of a workspace
  is connected, its other files are pulled every
  `overleaf-workspace-pull-interval` seconds.
- `overleaf-workspace-pull` does the same on demand. Files changed only on
  Overleaf are updated, files changed only locally are kept, and changes on
  both sides are merged. When they overlap, the local file stays untouched and
  `overleaf-workspace-resolve` merges it with ediff.
- `overleaf-workspace-push` sends documents changed only locally, such as
  resolved conflicts or edits made while they were closed, to Overleaf. A
  document that also changed on Overleaf since the last pull is skipped until
  you pull. Opening a changed document sends its changes as well.
- `overleaf-workspace-upload` adds a local file to the project at the same
  path, creating folders as needed; text files become live documents.

`overleaf-workspace-status` lists every file of the workspace with its state:
live, synced, changed locally, to resolve, missing locally, or not uploaded.
Local files excluded by `.gitignore` (the repository's rules if the workspace is
in one, otherwise its own `.gitignore` files) or by
`overleaf-workspace-ignored-files` (build artifacts like `.aux` and `.log` by
default) are hidden; `i` shows them, and they can be uploaded like any other
file. In that buffer, `RET` visits a file, `d` shows how it differs from the
server's version, `U` uploads it, `r` resolves it, `F` pulls, `P` pushes, `g` refreshes,
`?` or `h` opens a menu of these commands for the file at point, and `m` the
menu with all Overleaf commands. The keys are also listed below the files. The mode line of workspace documents shows `↻` while pulling
and `!N` when N files need resolving.

Syncing is conservative: only files present in the project are synced,
nothing is ever deleted, and new local files reach Overleaf only through
`overleaf-workspace-upload`. Changed binary files are not pushed. The workspace keeps its state in a `.overleaf`
directory at its root; add it to `.gitignore` if the project is under version
control. Merging needs `diff3` (GNU diffutils).

### Keybindings
To make Overleaf keybindings available in LaTeX buffers, bind a key to `overleaf-command-map`, like so:

- For the built-in `tex-mode`:

```elisp
(with-eval-after-load 'tex-mode
  (keymap-set latex-mode-map "C-c o" overleaf-command-map))
```

- For [AUCTeX](https://www.gnu.org/software/auctex/manual/auctex/Installation.html#Installation):

```elisp
(with-eval-after-load 'latex
  (keymap-set LaTeX-mode-map "C-c o" overleaf-command-map))
```

- For `bibtex-mode`:

```elisp
(with-eval-after-load 'bibtex
    (keymap-set bibtex-mode-map "C-c o" overleaf-command-map))
```

The available keybindings are then:
  - `[prefix] m` (or `[prefix] ?`) - the Overleaf menu (see below)
  - `[prefix] c` - (re)-connect
  - `[prefix] d` - disconnect
  - `[prefix] t` - toggle track-changes
  - `[prefix] s` - toggle auto-save
  - `[prefix] b` - browse project
  - `[prefix] f` - find file
  - `[prefix] g` - go to the cursor of another user
  - `[prefix] l` - list users' cursor positions in an xref buffer

### Menu
`[prefix] m` (or `M-x overleaf-dispatch`) opens a transient menu, in the style
of magit, with all Overleaf commands. Its header shows whether the current
buffer is connected and how many edits are waiting to be sent, and, in a
workspace, when it was last pulled, with what result, and how many files need
resolving. Commands that don't apply right now are greyed out.


## Troubleshooting
Rather verbose logging may be enabled by setting `overleaf-debug` to `t`.
The log message will be collected in a buffer `*overleaf-[document-id]*`.

Feel free to open an issue providing this log.

## Alternatives
- [GhostText](https://github.com/fregante/GhostText) works pretty well in conjunction with [Atomic Chrome](https://github.com/alpha22jp/atomic-chrome)

  Had I realized this solution existed, I probably wouldn't have started this project. However, the solution here is still useful and provides some functionality on top (like jumping to other peoples cursors).


## To-do
- [ ] work out edge case: receiving changes while still decoding doc
- [ ] store project and document names in buffer-locals

## Acknowledgements
Much of the work in version 1.1.8, including the synchronization fixes, the
test suite with its simulated Overleaf server, and the workspace support, was
developed with [Claude](https://claude.ai), an AI model by Anthropic.
