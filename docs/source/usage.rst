Usage
=====

.. _installation:

Installation
------------

To use MisTTY,

 1. install its package from `MELPA or MELPA Stable  <https://melpa.org/#/getting-started>`_, using :kbd:`M-x package-install mistty` or from source using :kbd:`M-x package-vc-install https://github.com/szermatt/mistty`
 2. (optional) install the module with :kbd:`M-x mistty-install-dwim`,
    as described in :ref:`installmod`
 3. launch it with :kbd:`M-x mistty`, as described in :ref:`launching`.

You'll likely want to eventually bind that to some shortcut:

.. code-block:: elisp

    (use-package mistty
      :bind (("C-c s" . mistty)))

Also, unless the shell you're using does it automatically, you might
also need to configure it to send out directory tracking information,
see :ref:`dirtrack`.

.. _installmod:

Module with Alacritty
^^^^^^^^^^^^^^^^^^^^^

  .. index::
     pair: variable; mistty-terminal-type
     pair: variable; mistty-alacritty-term-name
     pair: variable; mistty-install-dir
     pair: variable; mistty-install-keep-output


While MisTTY can fall back to using `eterm`, built into Emacs, for
terminal emulation, it works better if it can use `alacritty`.

While it takes some efforts to get `alacritty` work, doing so
addresses limitations of `eterm`, such as lack of support for modern
terminal features, and has issues with unicode.

To install the module from Emacs, run `M-x mistty-install` or `M-x
mistty-install-dwim`, which automatically choose the best option, that
is, either downloading the prebuilt module binary from github or
building it locally from source. (You might need to run `M-x
load-library mistty-install` first.)

You'll need `curl` on your PATH to download anything and Rust
(`cargo`) to compile from source.

By default, the module is installed next to `mistty-install.el`, if
the directory is writable, or in `user-emacs-directory` (usually
`~/.emacs.d` or `~/.config/emacs`) :kbd:`M-x customize-option
mistty-intall-dir`

If you want to keep the command output after a successful
installation, to see exactly what was done, :kbd:`M-x customize-option
mistty-install-keep-output`.

If you prefer, you can download the released binary module or the
released source code from github yourself. Make sure you download the
version that corresponds to the installed package and put the file in
a directory on the `load-path` without renaming them. When in doubt,
check the expected module file name reported by the command
``mistty-about``. The binary modules are included in the `release
assets <https://github.com/szermatt/mistty/releases>`_.

You can also compile the module locally by following these steps:

1. checkout mistty

.. code-block:: bash

   git checkout https://github.com/szermatt/mistty

2. add the directory to your `load-path`

   Doing this ensures that the version of the module you're using
   matches the version of MisTTY's lisp code.

3. install `rust <https://rust-lang.org/tools/install/>`_

4. compile the module

.. code-block:: bash

   cargo build --release

5. rename the module so it can be picked up by Emacs

   On Linux:

   .. code-block:: bash

      cp target/release/libmistty_alacritty_vt.so mistty-alacritty-vt-dev.so


   On MacOS:

   .. code-block:: bash

      cp target/release/libmistty_alacritty_vt.dylib mistty-alacritty-vt-dev.dylib

6. install the alacritty terminfo (optional)

   This allows you to set the `TERM` environment variable to
   `alacritty` which supports 24bit colors. Without it, alacritty
   will still work, with `TERM` set to `xterm-256color` or `xterm`.

   If the `alacritty` terminfo is installed, MisTTY uses `alacritty`
   automatically; otherwise it falls back to `xterm-256color`. You can
   also configure the `TERM` value explicitly using :kbd:`M-x
   customize-option mistty-alacritty-term-name`.

   Check if this isn't already installed:

   .. code-block:: bash

      infocmp alacritty

   If `infocmp` fails, install it globally using:

   .. code-block:: bash

      sudo tic -xe alacritty,alacritty-direct extras/alacritty.info

   Or for the current user using:

   .. code-block:: bash

      tic -x -o "$HOME/.terminfo" extras/alacritty.info


Once you have installed the module MisTTY will use `alacritty` as
terminal type. If you want to go back to `eterm`, you can select the
terminal emulator you'd like to use using :kbd:`M-x customize-option
mistty-terminal-type`

.. _launching:

Launching
---------

To create a new interactive shell buffer in MisTTY mode, call
:kbd:`M-x mistty`, which either creates a new shell or goes to an
existing MisTTY buffer, or :kbd:`M-x mistty-create`, which creates a
new MisTTY buffer.

Here's a quick list of the commands defined by the MisTTY package,
their behavior and arguments:

  .. index::
     pair: command; mistty-create
     pair: command; mistty
     pair: command; mistty-create-other-window
     pair: command; mistty-other-window
     pair: variable; mistty-shell-command
     pair: variable; mistty-process-env
     pair: variable; explicit-shell-file-name
     pair: variable; shell-file-name
     pair: variable; mistty-buffer-name

mistty-create : command
    This command launches a new interactive shell in a
    MisTTY buffer in the current buffer's ``default-directory``.

    The shell that is launched is the one that's configured with
    :kbd:`M-x configure-option mistty-shell-command`. If
    ``mistty-shell-command`` is not set, MisTTY falls back to
    ``explicit-shell-file-name``, ``shell-file-name``, then
    the environment variables :envvar:`ESHELL` and :envvar:`SHELL`.

    Additional environment variables for the process can be configured
    as a list of ``"VAR=value"`` strings using :kbd:`M-x
    customize-option mistty-process-env`.

    With a prefix argument, this command asks for a directory for the
    new shell, instead of using the current buffer's current
    directory. This is particularly useful if you want to run shell
    on a remote host. (:ref:`remote_shells`)

    By default, new buffers are called "\*mistty\*", or, if you use
    TRAMP "\*mistty\@hostname\*". You can configure this with :kbd:`M-x
    customize-option mistty-buffer-name`.

mistty : command
    This command creates a new MisTTY buffer the first time it is
    called. Afterwards, it'll try to guess what's most appropriate,
    displaying an existing MisTTY buffer or creating a new one.

    With a prefix argument, this command always creates a new buffer.

    .. index:: pair: command; mistty-other-window

mistty-other-window : command
    This command does the same as ``mistty`` but opens the buffer in
    another window.

mistty-create-other-window: command
    This command does the same as ``mistty-create``, but opens the
    buffer in another window.


If you need more control on how MisTTY windows are handled than what's
provided by the ``-other-window`` variants, you can configure it using
:kbd:`M-x customize-option display-comint-buffer-action` or :kbd:`M-x
customize-option display-buffer-alist`. In the latter case, note that
MisTTY buffers belong to the ``comint`` category, just like shell
buffers.

See the section "Window Choice" of the Emacs manual for details.

  .. index::
     pair: command; mistty-in-project
     pair: command; mistty-ssh
     pair: command; mistty-docker

mistty-in-project: command
    This command creates a new MisTTY buffer in the root directory of
    the current project the first time it is called. Afterwards, it'll
    try to guess what's most appropriate, displaying an existing
    MisTTY buffer or creating a new one.

    With a prefix argument, this command always creates a new buffer.

    Note that if you want :kbd:`M-x project-kill-buffers` to kill such
    buffers, you'll want to execute
    ``mistty-project-init-kill-buffer`` somewhere in your
    configuration or tell :kbd:`M-x configure-option
    project-kill-buffer-conditions` about MisTTY.

mistty-ssh : command
    This command creates a new MisTTY buffer connected to another host
    using SSH. This is just a shortcut that uses TRAMP to connect to a
    remote host. (:ref:`remote_shells`)

mistty-docker: command
    This command creates a new MisTTY buffer connected to
    a docker instance. This requires the docker command-line tool to
    be installed. This is just a shortcut that uses TRAMP to connect
    to a remote host. (:ref:`remote_shells`)

.. _term-vs-scroll:

Terminal vs. Scrollback
-----------------------

MisTTY buffers are divided into two distinct zones, exhibiting
different behaviors:

::

    ┌──────────────────────┐
    │                      │
    │   scrollback zone    │
    │                      │
    └──────────────────────┘
  ┌ ┌──────────────────────┐
  │ │                      │
  │ │   terminal zone      │
  │ │                      │
  └ └──────────────────────┘

The **scrollback zone**, is where you can see commands that have
previously been executed and their output, which scrolled out of the
terminal zone.

The **terminal zone**, marked by a purple line on the left of the
window, is where you can type command and interact with the
terminal. In this zone, :kbd:`TAB` triggers the shell completion, if
available. With some shells, you'll see autosuggestions as you type.

The scrollback zone operates like a standard Emacs buffer, allowing
you to modify it freely.

The terminal zone, on the other hand, imposes certain limitations.
While a shell is attached, you can edit the command you are about to
execute, but you can't modify the prompt itself. Any changes made to
the prompt will be reverted by the shell.

The terminal zone is where the magic happens: this is where you can
use a mix of Emacs and shell key bindings to edit the command
line. The trickiest part is choosing which key bindings you want Emacs
to handle and which key bindings you want the shell to handle.

To quickly jump between these two zones you can execute `M-x
mistty-toggle` usually bound to `C-c C-j`.

By default, Emacs intercepts most key bindings, but a few are sent directly to the terminal:

- :kbd:`RET`: Executes the command in the shell.
- :kbd:`TAB`: Initiates command completion in the shell.
- :kbd:`C-a`: Moves the cursor to the beginning of the line.
- :kbd:`C-e`: Moves the cursor to the end of the line.
- :kbd:`C-d`: Deletes the next character or exits the program.
- :kbd:`M-p`: Navigates upwards in the command history (equivalent to :kbd:`C-p` in the terminal).
- :kbd:`M-n`: Navigates downwards in the command history (equivalent to :kbd:`C-n` in the terminal).
- :kbd:`M-r`: Invokes reverse command history search (equivalent to :kbd:`C-r` in the terminal). See :ref:`bs`.
- :kbd:`M-.`: Inserts the last argument from command history.

Additionally, :kbd:`C-c C-c` sends the TERM signal to the terminal.

The program connected to the terminal determines the actual effects of
the shortcuts above. While most shells and command-line editing tools
support these shortcuts by default, behavior may vary.

.. warning::

    MisTTY will not function if your shell is configured to use **VI
    mode** by default. Please **disable VI mode** before utilizing
    MisTTY. For instructions on disabling VI mode specifically for
    MisTTY buffers, while preserving it otherwise, consult see
    :ref:`shells`. VI mode must be disabled even if you plan to use VI
    commands through Evil.

    More generally, MisTTY relies on a set of common keybindings and
    behaviors to communicate with the terminal applications and will
    not behave properly if the application doesn't understand these or
    interpret them in an unusual way. For a list of these keybindings,
    see :ref:`keybindings`.

To get the most out of MisTTY, it's worth it to take the time to
configure it to send to the terminal the shell key bindings that you
actually use and keep everything else behaving as usual for your Emacs
configuration.

.. _modes:

Terminal Zone Modes and Keyboard
--------------------------------

.. index::
   pair: map; mistty-prompt-map
   pair: map; mistty-mode-map
   pair: map; mistty-fullscreen-mode-map
   pair: map; mistty-special-prompt-map
   pair: command; mistty-yank

As explained above, the scrollback zone and terminal zone behave
differently and have different set of keybindings. While the keymap
`mistty-mode-map` is active in the whole buffer, the terminal zone has
different maps active at different times, depending on terminal state.

In the initial state, you should see the following tag in the mode
line ``misTTY >_`` which tells you that you're in the prompt state and
that, for the most part, normal Emacs editing tools are available.
Only a few keybindings, documented in the previous section, are sent
directly to the terminal. This is defined in `mistty-prompt-map`.

If you start a command that takes over the whole screen, such as
`less` or `vi`, the mode line switches to ``misTTY [_] ⌨``. This tells
you that the terminal is in the fullscreen state. The terminal zone
functions just like a normal terminal and most key sequences - by
default, all but the ones starting with `C-c` and `C-x`, plus `M-x` -
are sent directly to the terminal application. This is defined in
`mistty-fullscreen-mode-map`.

In fullscreen mode, MisTTY supports only limited editing in the
terminal zone: inserts and single-line deletes at the cursor position
are replayed to the terminal, while other edits are reverted. Because
`mistty-fullscreen-mode-map` forwards keys such as :kbd:`C-y` to the
terminal, `M-x mistty-yank`, bound by default to :kbd:`C-c C-y`, can
be used to paste text directly without switching keymaps. You can also
run editing commands via `M-x` or switch keymaps with :kbd:`C-c C-k`
to use Emacs commands that insert or delete text at the cursor (such
as `yank` or `backward-kill-word`).

.. note::
   The examples in this section show icons displayed for the default
   icon theme.  The actual icons displayed in the mode line depend on
   the icon theme selected with `M-x customize-option mistty-tag-theme`.
   You can get better-looking icons by installing and configuring
   `nerd-icons <https://github.com/rainstormstudio/nerd-icons.el>`_
   and setting `mistty-tag-theme to `'nerd-icons`.


.. index::
   pair: command; mistty-toggle-keymap
   pair: variable; mistty-terminal-zone-keymap

In either of these modes, you can type :kbd:`C-c C-k` or run `M-x
mistty-toggle-keymap` to switch between the `mistty-prompt-map` and
`mistty-fullscreen-mode-map`. This way you can use normal Emacs
shortcuts while in fullscreen mode or send key sequences directly to
the terminal while in prompt mode.

* `mistty-prompt-map`
   sends some keys to the terminal. This is useful in situations where
   you want to have access to Emacs commands on the terminal .Bind to
   this map the keys you usually use on a command line prompt and map
   them to `mistty-send-key`.

* `mistty-fullscreen-mode-map`
   sends almost all keys to the terminal, leaving out only `C-c` and
   `C-x` and `M-x` as important Emacs shortcuts. Bind to `nil` the
   keys that correspond to Emacs command you always want to have
   available.

Here's an example configuration that makes C-r and shift-return
available on prompts, keep yank and help always available:

.. code-block:: elisp

  (use-package mistty
    :bind (:map mistty-prompt-map
            ("C-r" . mistty-send-key)
            ("S-<return>" . mistty-send-key)
           :map mistty-fullscreen-mode-map
            ("C-y" . nil) ;; yank
            ("M-y" . nil) ;; yank-pop
            ("C-h" . nil)))


As you switch between these maps, you'll notice, that a little
keyboard sign, ``⌨`` appears and disappears from the mode-line. ``⌨``
indicates that `mistty-fullscreen-mode-map` is active.

To change which keymap is installed by default, customize
`mistty-terminal-zone-keymap` with `M-x customize-option
mistty-terminal-zone-keymap`:

- ``'auto`` (the default): install `mistty-prompt-map` in prompt mode
  and `mistty-fullscreen-mode-map` in fullscreen mode.
- ``'prompt``: always install `mistty-prompt-map`, in fullscreen mode
  as well as in prompt mode.
- ``'fullscreen``: always install `mistty-fullscreen-mode-map`, in
  fullscreen mode as well as in prompt mode.

Regardless of the value of `mistty-terminal-zone-keymap`, you can still use
:kbd:`C-c C-k` (`mistty-toggle-keymap`) to toggle between
`mistty-prompt-map` and `mistty-fullscreen-mode-map`.

.. index::
   pair: command; mistty-keyboard-capture
   pair: variable; mistty-exit-keyboard-capture-key

Sometimes, even `mistty-fullscreen-mode-map` is not enough as you want
to send `C-c` or `C-x` directly to the terminal.

You can do that by prefixing the keys with :kbd:`C-q`, so :kbd:`C-q
C-c` will send `C-c` to the terminal and :kbd:`C-q C-x` will send
`C-x`.

If typing :kbd:`C-q` gets tedious, you can switch to the keyboard
capture mode with `M-x mistty-capture-keyboard` normally bound to
:kbd:`C-C C-q`. In keyboard capture mode, everything is sent to the
terminal except for the exit key, :kbd:`C-g` by default. In that
model, the mode-line shows ``misTTY [#]``.

The exit key can be configured with `M-x configure-option
mistty-exit-capture-keyboard-key`.

Three additional modes are worth noting:

When no prompt is detected - for example while a command is running
and waiting for input without a recognized prompt - the mode line
shows ``misTTY …``. In this non-prompt mode, `mistty-prompt-map`
remains active, and MisTTY supports the same limited editing as in
fullscreen mode: inserts and single-line deletes at the cursor
position are replayed to the terminal, while other edits are reverted.

When, in prompt mode, MisTTY detects a special shell prompt, such as
i-search or reverse-i-search, the mode line switches to ``misTTY
←↑↓→``. This tells you that editing is limited to inserts and
single-line deletes at the cursor position, such as `yank`,
`backward-kill-word` or `completion-at-point`, and that the arrow keys
are sent to the terminal. This is configured using `M-x
configure-option mistty-special-prompt-regexps` and the keybinding is
defined in `mistty-special-prompt-map`. This is described in
:ref:`bs`.

When, in prompt mode, MisTTY detects an Emacs command that multiple
commands to execute, the mode-line switches to ``misTTY …`` to signal
that and the terminal mode behaves temporarily as a normal Emacs
buffer. This is described in :ref:`longrunning`


.. _kbdcfg:

Keyboard Configuration
----------------------

To configure MisTTY to send a key sequence to the terminal in a
specific mode, bind these keys in one of the map described above to
`mistty-send-key`, which forwards the key sequence to the terminal.

The following commands are useful for sending key sequences to the
current shell or terminal program:

.. index::
   pair: command; mistty-send-key
   pair: variable; mistty-translation-map

**mistty-send-key** : command
    This command, when called interactively, forwards the key from
    which it was invoked. It is designed to be bound to the shell key
    bindings you wish to function in the terminal zone,
    `mistty-prompt-map`.

    For example, to search in the shell command history, typically
    bound to :kbd:`C-r`, MisTTY binds it to :kbd:`M-r`, similar to
    comint. However, if you'd prefer to use the original binding, you
    can do the following:

    .. code-block:: elisp

        (keymap-set mistty-prompt-map "C-r" #'mistty-send-key)

    To have the key available in both the scrollback and terminal
    zones, bind it to `mistty-mode-map` instead.

    If you would like to send arbitrary keys to the terminal, bind
    them to `mistty-send-key` and add a mapping to
    `mistty-translation-map` You can also send arbitrary keys to
    `mistty-send-key`. For example if you wanted to send arrow keys to
    the terminal when you press the movement control keys on Emacs on
    special prompts as well as in fullscreen mode, you could do it
    like that:

    .. code-block:: elisp

      (use-package mistty
        :bind (:map mistty-special-prompt-map
                  ("C-n" . mistty-send-key)
                  ("C-p" . mistty-send-key)
                  ("C-b" . mistty-send-key)
                  ("C-f" . mistty-send-key)
               :map mistty-translation-keymap
                  ("C-p" . [down])
                  ("C-n" . [up])
                  ("C-b" . [left])
                  ("C-f" . [right])))

    You can also define custom commands that do arbitrary mapping, and
    bind them in both `mistty-special-prompt-map` and
    `mistty-fullscreen-mode-map`.

    .. code-block:: elisp

       (defun my-mistty-M-s (n)
         (interactive "p")
         (mistty-send-key n (kbd "M-s")))
       (keymap-set mistty-prompt-map "C-c a" #'my-mistty-M-s)

.. index:: pair: command; mistty-send-last-key

**mistty-send-last-key** : command
    This command forwards the last key combination from the sequence
    it was invoked from to the terminal. For instance, :kbd:`C-c C-c`
    is bound to `mistty-send-last-key`, such that the terminal
    ultimately receives just :kbd:`C-c`.

For quick testing or for shell shortcuts you use infrequently, use
the :kbd:`C-q` prefix to bypass Emacs key bindings and send keys
directly to the terminal. For example, pressing :kbd:`C-q <right>`
sends a right-arrow key press to the terminal instead of moving the
cursor.

.. index:: pair: command; mistty-capture-keyboard

If further control is needed, try out:

**mistty-capture-keyboard** : command
  This command sends all keys you press to the terminal until you
  press :kbd:`C-g`.

  By default, it is bound to :kbd:`C-c C-q`.

.. index:: pair: command; mistty-newline

**mistty-newline** : command
    This command sends a single newline as bracketed paste, meaning
    that the newline should be inserted as-is and not execute the
    current command.

    By default, it is bound to :kbd:`S-<return>`.

.. _navigation:

Navigating the scrollback zone
------------------------------

.. index:: pair: command; mistty-toggle

:kbd:`C-c C-j` jumps between the terminal and scrollback zone. If the
point is in the terminal zone, but not at cursor, the point is
moved to the cursor.

.. index:: pair: command; mistty-end-of-line-goto-cursor

The first call to this command moves the point to the end of the line.
The second call moves the point to the cursor.

It is bound to `C-e` by default, so that `:kbd:`C-e C-e` behaves as
`mistty-goto-cursor`.

.. index:: pair: command; mistty-goto-cursor

:kbd:`M-x mistty-goto-cursor` moves the point back inside the prompt.

.. index:: pair: command; mistty-previous-output

:kbd:`C-c C-p` or :kbd:`M-x mistty-goto-previous-output` goes to the
beginning of the previous command output. This is useful to if the
buffer has scrolled too far and you want to see it from the beginning.

.. index:: pair: command; mistty-next-output

:kbd:`C-c C-n` or :kbd:`M-x mistty-goto-next-output` does the reverse,
that is, it goes to the next command output.

.. index:: pair: command; mistty-select-output

:kbd:`C-c C-o` or :kbd:`M-x mistty-select-output` selects the command
output at or before point. With an argument, selects the Nth previous
command output.

.. index:: pair: command; mistty-create-buffer-with-output

:kbd:`C-c C-r` or :kbd:`M-x mistty-create-buffer-with-output` creates
a new buffer containing the command output at or before point. With an
argument, creates a buffer containing the Nth previous command output.

.. index:: pair: command; mistty-goto-previous-input

:kbd:`M-x mistty-goto-previous-input` goes to the beginning of the
previous command input, that is, the previous prompt. While this is a
way of going back the command you've previously input, it's best to
use the shell native command history, as discussed in :ref:`history`.

.. index:: pair: command; mistty-goto-next-input

:kbd:`M-x mistty-goto-next-input` goes to the next command input.

.. index::
   pair: command; mistty-clear
   pair: variable; mistty-allow-clearing-scrollback

:kbd:`C-c C-l` or :kbd:`M-x mistty-clear` deletes the content of the
buffer until the current prompt. With a numeric argument N, it deletes
the content of the buffer until the Nth previous prompt.

Alternatively, if you prefer clearing the scrollback zone from the
command line instead of using an Emacs command, you can also do
:kbd:`M-x customize-option mistty-allow-clearing-scrollback` to let
the ``reset`` and ``clear`` commands clear the whole buffer instead of
just the terminal zone.

MisTTY defines an index for imenu, so that :kbd:`M-x imenu` lets you
select commands and outputs to go to. This also allows packages based
on imenu to work, such as `breadcrumbs
<https://github.com/joaotavora/breadcrumb>`_ that can display the
current command in a header, if enabled in a MisTTY buffer.

.. note::
   If imenu shows strange commands, consider adding an OSC133 B
   code ("\033]133;B\007") at the end of your prompt so MisTTY knows
   when the prompt ends and where user input begins. See :ref:`osc`

Additionally, MisTTY defines prompts as defuns, so any function that
applies on defun applies on prompts in a MisTTY buffer, so, for
example:

  - :kbd:`C-x n d` or :kbd:`M-x narrow-to-defun`, narrows the buffer
    to the current prompt and its output
  - :kbd:`C-M a` or :kbd:`M-x beginning-to-defun`, moves point
    to the beginning of the current prompt
  - :kbd:`C-M e` or :kbd:`M-x end-to-defun`, moves point to the end
    of the current prompt's output
  - :kbd:`C-M h` or :kbd:`M-x mark-defun`, marks the current prompt
    and its output

.. _history:

Command History
---------------

MisTTY doesn't track command history. It relies instead on being able
to access the history of the different interactive command-line tools.

The command history available in most shells and command-line editing tools is
available in MisTTY using the following shortcuts:

- :kbd:`M-p` moves up command history
- :kbd:`M-n` moves down command history
- :kbd:`M-r` triggers a backward search in command history (:ref:`bs`)
- :kbd:`M-.` insert the last argument from command history

To get the same key bindings you'd get in a normal terminal, you can
bind :kbd:`C-p`, :kbd:`C-n`, or :kbd:`C-r` to ``mistty-send-key``
in the terminal zone of the MisTTY buffer. For example:

.. code-block:: elisp

    (keymap-set mistty-prompt-map "C-p" #'mistty-send-key)
    (keymap-set mistty-prompt-map "C-n" #'mistty-send-key)
    (keymap-set mistty-prompt-map "C-r" #'mistty-send-key)

.. _bs:

Backward Search
---------------

.. index::
   pair: map; mistty-special-prompt-map
   pair: variable; mistty-special-prompt-regexps
   pair: variable; mistty-special-prompt-map

Within various shells, pressing :kbd:`C-r` or :kbd:`M-r` activates a
special backward search mode, where editing options are limited.
MisTTY identifies this mode using the regular expressions set in
:kbd:`M-x customize-option mistty-special-prompt-regexps`.

When this mode is active:

- You can append or delete text but cannot modify it. Though yanking
  text and word deletion are still possible, most Emacs editing
  won't work.

- The modeline displays "FE:run" to indicate Forbid Edit mode.

- Arrow keys are sent directly to the terminal, which is beneficial
  for shells like Fish that allow selection from multiple choices. To
  customize this functionality, adjust key bindings in
  ``mistty-special-prompt-map``, which extends ``mistty-prompt-map``
  in this mode.

- Pressing :kbd:`C-g` sends a signal to the terminal and typically
  exits backward search mode without making a selection.

.. _mouse:

Mouse Support
-------------

MisTTY can forward mouse clicks and drags to application that request
it when the current terminal is alacritty.

If the application currently running on the terminal supports the
mouse, you'll see an icon that looks like ▮ on the mode line - or a
mouse if you've enabled and configured
`nerd-icons <https://github.com/rainstormstudio/nerd-icons.el>`_

You can click on that icon or run `M-x mistty-toggle-mouse` or
:kbd:`C-c C-a` to temporarily turn mouse reporting on or off.

You can set `M-x customize-option mistty-allow-mouse-reporting` to
turn off mouse reporting by default.

.. index::
   pair: variable; mistty-allow-click-to-move

In prompt mode, MisTTY can also move the cursor via mouse clicks.
This is configured with :kbd:`M-x customize-option
mistty-allow-click-to-move`. It can be set to:

- ``'osc133``: Use clicks to move the cursor when the shell reports support
  through OSC 133 ``click_events=1``.
- ``'always``: Always use clicks to move the cursor when mouse reporting is
  supported.
- ``nil`` (default): Disabled; cursor movement on prompt uses arrow keys.

Note that this setting operates independently of
``mistty-allow-mouse-reporting``; you can use click-to-move even when
general mouse reporting to terminal applications is disabled.

.. _colors:

Colors
------

The terminal supports ANSI colors, bright ANSI colors, 256 color
palette and 24 bit color palette. It doesn't support dim colors.

ANSI colors and bright ANSI colors are defined on Emacs by their
faces. The face used depend on the terminal type:

- `eterm` uses the Term color faces, such as `term-color-yellow`.
  These can be configured on `M-x customize-group term`. The default
  face is defined by `term-face`.

- `alacritty` uses the ANSI color faces, such as `ansi-color-yellow`.
  These can be configured on `M-x customize-group ansi-colors`. The
  default face is defined by `default`.

Note that if you edit a face or change themes, only the default
foreground and background of the shell change immediately. Updating
any other colors require redrawing the terminal.

Support for 256 colors require the termcap entry defined by the `TERM`
environment variable to haves support for that. `alacritty`
`eterm-color`, `xterm-256color` and `xterm-direct` all support 256
colors, but `xterm`, for example, doesn't.

Support for 24bit colors in applications also require the termcap
entry to have support for that, such as `alacritty`, `eterm-color`,
`xterm-direct`, but some application require additional setting, such
as setting the environment variable `COLORTERM=truecolor`. MisTTY sets
`COLORTERM=truecolor` by default via :kbd:`M-x customize-option
mistty-process-env`.

.. _size:

Terminal Size
-------------
  .. index::
     pair: variable; mistty-default-terminal-size
     pair: command; mistty-fit-to-window
     pair: command; mistty-set-terminal-size
     pair: command; mistty-grow-vertically
     pair: command; mistty-shrink-vertically
     pair: command; mistty-toggle-size-tracks-window

MisTTY tracks the size of the windows that display the buffer and
adapts the terminal size to match.

When in prompt mode, all that really matters is the terminal width and
you might not notice it. When in fullscreen mode, both width and
height matter.

On graphical displays, Emacs resizes lines dynamically to fit their
content. This means that a fullscreen terminal that was set to 40
lines to match the window size can suddenly not fit into the window
anymore, because the terminal currently displays text in a script
that's larger than expected, or, very often emojis.

This is especially annoying on MacOS, where the Apple emojis have
fixed sizes. Emacs uses the Apple emoji font by default, but you can
reduce line height issues by `choosing another one
<http://xahlee.info/emacs/emacs/emacs_set_font_emoji.html>`_.

MisTTY does its best to detect situations where the terminal grows too
tall for the window and shrink it as needed so the entire screen fits.
You can also force it to recompute the terminal size to fit the
current window with ``mistty-fit-to-window``, bound to :kbd:`C-c C-f`.

You may prefer to set size manually with ``mistty-grow-vertically``,
bound to :kbd:`C-c >` and ``mistty-shrink-vertically``, bound to
:kbd:`C-c <` or with ``mistty-set-terminal-size``. If you prefer a
fixed terminal size, set it once and for all for future terminals
using :kbd:`M-x customize-option mistty-default-terminal-size`.

Calling ``mistty-toggle-size-track-window`` :kbd:`C-c C-t` on a
terminal with a fixed size turns on window tracking again for that
buffer.

.. _cap:

Completion-at-point
-------------------

When in a MisTTY buffer, it's best to rely on the completion or
autosuggestions provided by the shell or other command-line tool
currently running, as they're more up-to-date and context-sensitive
than what Emacs can provide.

However, some form of Emacs-based completion can still be useful from
inside of a MisTTY buffer, to complete abbreviations, expand templates
or add emojis.

The following completion packages are known to work with MisTTY out of
the box, including auto-completion, if enabled:

- Emacs builtin `complete-in-region`
- `corfu <https://github.com/minad/corfu>`_
- `company-mode <http://company-mode.github.io>`_

Emacs `hippie-expand` also works. That's not completion, but it's
close.

Other packages might work or might be made to work with some efforts.
Auto-completion is usually the main challenge, described in
:ref:`autocomplete`. Please file a bug (:ref:`reporting`) if you
encounter issues with other completion packages.

Autosuggestions
^^^^^^^^^^^^^^^
.. index::
   pair: variable; mistty-wrap-capf-functions

``completion-at-point`` completes the text *around* the point.
This is generally convenient, but gets confused by shell
autosuggestions, available in Fish or ZSH.

What if you typed "com" and the shell helpfully suggests "completion"?
The buffer would look like: "com<>pletion", with <> representing
the point. ``completion-at-point`` would then think you typed
"completion" and not suggest anything else.

To avoid that problem MisTTY modifies the functions it finds in
``completion-at-point-functions`` so that they just won't see
anything after the point when in the terminal region. In the example
above, they'd only complete "com", not "completion".

That is, ``completion-at-point`` in the MisTTY terminal region
completes the text *before* the point.

If you don't like that or don't use a shell that supports
autosuggestions, you can turn this off with :kbd:`M-x customize-option
mistty-wrap-capf-functions`

.. _longrunning:

Template Expansion
------------------

Template expansion and other form of long-running editing command
might be confused by the way MisTTY work in the terminal region. See
:ref:`lrc` for details.

The following template expansion packages are known to work with
MisTTY out of the box, if enabled:

- Emacs built-in `tempo` package
- `tempel <https://github.com/minad/tempel>`_
- `yasnippet <https://github.com/joaotavora/yasnippet>`_

Other packages might work or might be made to work with some efforts.
Please file a bug (:ref:`reporting`) if you encounter issues with
other packages.

.. _dirtrack:

Directory Tracking
------------------

If you're using :program:`Bash` or :program:`Fish` version 4 or later,
as a shell, you'll discover that Emacs keeps track of the shell's
current directory, so commands like :kbd:`M-x find-file` know where to
start from.

If you're using any other shell, you'll need to configure it to tell
Emacs about its current directory, as described in :ref:`Directory
Tracking for Fish <fish_dirtrack>` and in :ref:`Directory Tracking for
Zsh <zsh_dirtrack>`.

:program:`Bash` out-of-the-box directory tracking also doesn't work in
shells you start using :program:`ssh` or :program:`docker`. For that
to work, the simplest solution is to start remote shells with
TRAMP. (:ref:`remote_shells`)

.. _remote_shells:

Remote Shells with TRAMP
------------------------

If the `default-directory` that is current when a new MisTTY buffer is
created contains a TRAMP path whose method supports it, MisTTY runs
the shell with the method, user and host *of that path*.

.. tip::

  :kbd:`C-u M-x mistty-create` asks for a directory instead of using
  the default one. This makes it possible to open a remote shell on a
  host that no buffer is visiting. See :ref:`launching`.

For this to work, MisTTY needs to know the shell executable to use on
that host. The value of ``mistty-shell-command`` or
``explicit-shell-file-name`` is interpreted as a local file within
that host, which might not always work.

To run different shells or set different environment variables on
different hosts, define different connection local profiles that set
``mistty-shell-command`` or ``mistty-process-env`` and bind them to
the TRAMP host, machine or user you want, as shown in the example
below. This is described in details in the *Emacs Lisp* manual, in the
section *Connection Local Variables*.

Example:

.. code-block:: elisp

  (connection-local-set-profile-variables
   'profile-usr-local-fish
   '((mistty-shell-command . ("/usr/local/bin/fish" "-i"))))

  (connection-local-set-profiles '(:machine "myhost.example")
   'profile-usr-local-fish)

By default, the name of TRAMP shells include the user and hostname, if
different from the current one. If you don't want that, configure it
on :kbd:`M-x customize-option mistty-buffer-name`.

.. _tramp_dirtrack:

Directory tracking and TRAMP
----------------------------

.. index::
   pair: variable; mistty-allow-tramp-path
   pair: variable; mistty-host-to-tramp-path-alist

Directory tracking (:ref:`dirtrack`) normally just works in TRAMP
shells started described in the previous section.

This isn't necessarily true of shells started from a MisTTY buffers,
by calling :program:`ssh`, :program:`docker` or :program:`sudo`, but
it is possible to make that work, as described below.

.. tip::

   The simplest way to connect a host or docker instance you don't
   want to configure is to just start it as described in
   :ref:`remote_shells` and use :program:`Bash` as your shell.
   Everything then just work out of the box, at least for Bash
   4.4 and later. (:ref:`bash_dirtrack`)

If you haven't already, configure your shell to tell Emacs about
directory changes, even :program:`Bash`. This is described in
:ref:`Directory Tracking for Bash <bash_dirtrack>`, in :ref:`Directory
Tracking for Fish <fish_dirtrack>`, and in :ref:`Directory Tracking for
Zsh <zsh_dirtrack>`.

Once this is done, the shell sends out file: URLs that include the
host name. By default, MisTTY will then use that to set the default
directory to remote file paths that include that hostname using the
default TRAMP method. For example, given the file: URL
``file:/example.com/var/log`` reported by the shell, MisTTY will
set the directory of its buffer to ``/-:example.com:/var/log``.

If you always connect to hosts using SSH, this is likely all you need,
if not, you can still make it work as follows:

- If you're using some other way of connecting to your host, configure
  it in :kbd:`M-x configure-option tramp-default-method`. You can also
  configure that on a per-host basis using :kbd:`M-x configure-option
  tramp-default-method-alist`

- If you're connecting to hosts in more diverse ways, you can
  configure the TRAMP path MisTTY should generate using :kbd:`M-x
  configure-option mistty-host-to-tramp-path-alist`

That said, if you need more than just SSH to connect to other hosts,
it might be overall just easier to start remote shells with TRAMP
(:ref:`remote_shells`) instead of the command line, because directory
tracking just works in that case.

If everything fails, if TRAMP is causing you too much trouble and you
just don't want MisTTY to generate remote paths at all, unset the
option :kbd:`M-x configure-option mistty-allow-tramp-paths`.

.. _keybindings:

Keybindings used by MisTTY
--------------------------

MisTTY relies on applications connected to the terminal to handle
keybindings in a common way, that is:

- Any printable character: Inserts the character at the cursor position.

- :kbd:`DEL` (ASCII 127): Deletes the preceding character.

- :kbd:`C-k` (ASCII 11): Deletes from the cursor to the end of the line.

- :kbd:`C-e` (ASCII 5): Moves the cursor to the end of the line.

- :kbd:`C-a` (ASCII 1): Moves the cursor to the beginning of the line.

- ``ESC [ 200 ~ ... ESC [ 201 ~`` (bracketed paste): Inserts
  characters verbatim, including tabs and newlines, allowing for
  multiline support.


These keybindings are supported by recent versions of bash, zsh, fish,
Python, and IPython.

When interacting with applications that do not support some or all of
these keybindings, operations may be limited. You will still be able
to insert characters and, when supported, delete them using backspace
or :kbd:`C-d`. However, you may not have access to Emacs-style
operations for moving the cursor or editing text.

It is important to note that in backward i-search mode within shells,
only character insertion and deletion are supported. Thus, while most
Emacs commands may not function, you can still use simple Emacs
commands that insert text after the cursor, such as ``yank`` (with no
special characters), or delete text before the cursor, such as
``backward-kill-word``. For more details, see :ref:`bs`

.. _osc:

Supported OSC Control Sequences
-------------------------------

OSC are optional “operating system command” control sequences that
programs can use to communicate with the terminal and Emacs.

Support for OSC sequences varies by terminal types. `alacritty` and
`eterm` don't support exactly the same set and their support might
differ. `alacritty` supports `additional OSC sequences
<https://alacritty.org/misc-alacritty-escapes.html>`_.

MisTTY supports the following OSC control sequences:

- *OSC 0; <title> ST* and *OSC 2; <title> ST* changes the window
  title. This sets the variable ``ansi-osc-window-title`` in the
  MisTTY buffer, which can then be referred to in
  ``frame-title-format`` to set the frame title dynamically. (on both
  `alacritty` and `eterm`)

- *OSC 7;file://<hostname>/<path> ST* reports the shell's current
  directory to Emacs. (on both
  `alacritty` and `eterm`) See :ref:`dirtrack`

- *OSC 8;;<url> ST <text> OSC 8;; ST* makes text clickable. (on both
  `alacritty` and `eterm`) with a button of category
  `ansi-osc-hyperlink`

  Example:

  .. code-block:: bash

    printf '\e]8;;http://example.com\e\\This is a link\e]8;;\e\\\n'

- *OSC 10;? ST* and *OSC 11;? ST* query the foreground or background
  color. The response is an hexadecimal 16 bit RGB value. (`eterm` supports
  only querying while `alacritty` supports the full set of options)

  Example: Querying the background color in Bash:

  .. code-block:: bash

    $ read -t 0.1 -rs -d \\ -p $'\e]11;?\e\\' bg
    $ echo "$bg" | strings
    ]11;rgb:1313/1c1c/2b2b

  Example: A Zsh function that can figure out whether you have a light
  or dark background:

  .. code-block:: zsh

    function bg_brightness {
        local bg
        if read -t 0.1 -rs -d \\ "?$(printf '\e]11;?\e\\')"  bg; then
            if [[ "$bg" =~ '11;rgb:([0-9a-f]{4})/([0-9a-f]{4})/([0-9a-f]{4})' ]]; then
                local r g b brightness
                typeset -i 10 r=16#${match[1]}
                typeset -i 10 g=16#${match[2]}
                typeset -i 10 b=16#${match[3]}
                (( brightness = ( 0.2126 * r + 0.7152 * g + 0.0722 * b ) * ( 256.0 / 0xffff ) ))
                if [[ $brightness -le 128 ]]; then
                    echo dark
                else
                    echo light
                fi
                return 0
            fi
        fi
        return 1
    }

.. _osc52:


.. index::
  pair: variable; mistty-alacritty-osc52


- *OSC 52 ; c ; <base64-encoded-text> ST*

  This escape sequence allows an application running on the terminal
  to share (copy)the content of its clipboard with Emacs and the rest of the
  system. (This is available only on `alacritty` terminals.)

  When MisTTY receives such a call, it puts the given text to the
  front of the kill ring.

  Only the clipboard type (c) is supported. Any other type supported by
  the spec (p q s 0-7) is ignored.

  Support for OSC52 can be configured with :kbd:`M-x customize-option
  mistty-alacritty-osc52`

- *OSC 52 ; c ; ? ST*

  This escape sequences allows an application running on the terminal
  to query the content of the clipboard (paste). The returned value is
  the same on as would be displayed by a :kbd:`C-y` `yank` command.
  (This is available only on `alacritty` terminals.)

  This is disabled by default since it can too easily be abused. It
  can be enabled with :kbd:`M-x customize-option
  mistty-alacritty-osc52`

.. _osc133:

- *OSC 133; A-D, P ; <options> ST*

Escape sequences that help terminals identify shell commands and their
output, originally defined by FinalTerm. (on both `alacritty` and
`eterm`)


Several terminals support OSC
133, such as `wezterm <https://wezterm.org/shell-integration.html>`_,
`kitty
<https://sw.kovidgoyal.net/kitty/shell-integration/#notes-for-shell-developers>`_
and `iTerm
<https://iterm2.com/documentation-shell-integration.html>`_, so you
might have it enabled already.

Without these commands, MisTTY uses heuristics to detect the beginning
of a prompt or of a command, they should normally not be necessary.
It's a good idea, however, to configure your shell to send them out.
The iTerm2 website has `ready-made scripts
<https://iterm2.com/documentation-shell-integration.html#install-by-hand>`_
to configure most shells to send out OSC 133 codes.

Starting with version 4.0.0, Fish sends out codes A, C and D
automatically, but you still need to send out B at the end of your
prompt.

*OSC 133;A[;<options>] ST* should be sent just before the start of a
prompt, usually from a precmd function. Sending out this code allows
MisTTY to know that user input is expected.

*OSC 133;A* supports semicolon-separated options. To identify the kind
of prompt (on `alacritty` only):

- ``k=i``: Initial (main) prompt. This is the default.
- ``k=s``: Secondary or continuation prompt (such as ``PS2`` on Bash).
  Unlike an initial prompt, this stays part of the current prompt
  rather than starting a new one. It must be paired with *OSC 133;B*
  at the end of the secondary prompt on the same line.

- ``k=c``: Continuation prompt. The difference with ``k=s`` is that it
  should be possible to move the cursor back to the initial prompt. This
  is otherwise identical to a secondary prompt.

For initial prompts, *OSC 133;A* also supports options that customize
how MisTTY moves the cursor on the prompt:

- ``click_events=1``: Kitty extension indicating that the shell accepts
  SGR mouse click events to position the cursor on the prompt (if allowed
  by the customization option ``mistty-allow-click-to-move``.)
- ``special_key=1``: Kitty extension instructing MisTTY to move the
  cursor left and right, including across lines, by sending
  ``\e[1;1u`` (left) and ``\e[1u`` (right) instead of the key sequences
  for the arrow keys.
- ``cl=line``: Move left and right on one line only.
- ``cl=m``: Move left and right across multiple lines using arrow keys
  only.
- ``cl=v`` or ``cl=w``: Move vertically across lines using up and down
  arrow keys, in addition to left and right.

*OSC 133;P;k=r ST* marks the start of a right prompt. ``k=r``
identifies a Right prompt. MisTTY having reliable position information
about right prompts is important for cursor movements and edits to
work.

*OSC 133;B ST* should be sent just after having written a prompt, to
signal the end of that prompt and the start of user input. It should
be sent out at the very end of the prompt. It to the last prompt
opened with *OSC 133;A* or *OSC 133;P*.

Sending out a OSC 133 B code allows MisTTY to mark prompts so that
commands such as `beginning-of-line` or `imenu` are aware of where
user input starts. This can be done independently of sending out the
other codes. Marking secondary prompts (``PS2``) with *OSC 133;A;k=s*
(or ``k=c``) and *OSC 133;B*, and right prompts with *OSC 133;P;k=r*,
lets MisTTY handle them without relying on heuristics.

.. code-block:: bash
   :caption: OSC 133 codes for bash prompts

   PS1=$PS1'\[\e]133;B\007\]'
   PS2='\[\e]133;A;k=s\007\]'$PS2'\[\e]133;B\007\]'

.. code-block:: zsh
   :caption: OSC 133 codes for zsh prompts

   PS1=$PS1$'%{\e]133;B\a%}'
   PS2=$'%{\e]133;A;k=s\a%}'$PS2$'%{\e]133;B\a%}'
   # If you use a right prompt:
   RPS1=$'%{\e]133;P;k=r\a%}'$RPS1$'%{\e]133;B\a%}'

.. code-block:: fish
   :caption: OSC 133 codes for fish prompts

   functions -c fish_prompt orig_fish_prompt

   function fish_prompt
     orig_fish_prompt
     printf "\033]133;B\007"
   end

   # If you use a right prompt:
   functions -c fish_right_prompt orig_fish_right_prompt

   function fish_right_prompt
     printf "\033]133;P;k=r\007"
     orig_fish_right_prompt
     printf "\033]133;B\007"
   end


*OSC 133; C[;<options>] ST* should be sent just before executing a
command. Sending out this code allows MisTTY
to know where the prompt ends.

The supported options are
  - `cmdline=<str>` which sets the command line executed by the shell
    encoded as with `printf %q` on bah
  - `cmdline_url=<str>` which encodes the same command line using
    percent encoding

The reported command-line is made available to
`mistty-command-finished-hook` and `imenu`. They're not otherwise
required for MisTTY operations, but are nice to have, especially if
your shell sends them by default, like `fish` does.

.. index::
   pair: variable; mistty-notify-on-command-finished
   pair: hook; mistty-command-finished-hook

*OSC 133;D[; <exit-status>] ST* should be sent at the end of the command,
or when the command is cancelled. It can include the integer exit status
of the command.

When MisTTY receives an OSC 133 D notification, it runs
``mistty-command-finished-hook`` with the exit status (see
:ref:`hooks`).

On Emacs 30 and later, MisTTY can also send a desktop notification when
a command finishes, controlled by :kbd:`M-x customize-option
mistty-notify-on-command-finished`:

- ``'unfocused``: Send a notification only if the MisTTY buffer is not
  focused (that is, not displayed in a selected window of a focused
  frame).
- ``t``: Always send a notification when a command completes.
- ``nil`` (default): Never send notifications.

Clicking on the desktop notification activates Emacs and switches to the
corresponding MisTTY buffer.

.. note::

   Different terminals may interpret OSC 133 codes differently. MisTTY
   supports codes A, B, C, D, and P for marking the user input and
   prompt sections and tracking command completion.
