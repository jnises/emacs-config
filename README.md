# Emacs configuration

Requires GNU Emacs 30.1 or later. Startup works offline using built-in
`use-package`, Project, EditorConfig, Eglot and completion at point.

The default theme is the built-in Modus Vivendi Tinted. Run
`M-x modus-themes-toggle` to switch between the dark and light tinted
themes for this session.

## Setup

For a fresh profile, clone into the Emacs configuration directory and copy
the example to the ignored local init file.

```sh
git clone https://github.com/jnises/emacs-config.git ~/.emacs.d
cd ~/.emacs.d
cp -n init.example.el init.el
```

For an existing checkout, compare `init.el` with `init.example.el` first.
Remove the old straight.el bootstrap and download settings from local
overrides. Keep any local customizations you still use.

## Optional packages

Emacs shows a startup reminder while any optional packages are missing.
Install GnuPG, run **M-x profile-install-packages**, then restart Emacs.
For a noninteractive install from the profile directory, run

```sh
emacs -Q --batch -l init.el -f profile-install-packages
```

The command installs missing Paredit, rainbow-delimiters, undo-tree, Magit,
rust-mode, yaml-mode and go-mode packages and their dependencies. It requires
signed indexes and packages from GNU and NonGNU ELPA. It uses a separate
`elpa-signed/` directory and keyring. It does not upgrade existing packages
or pin versions. Review upgrades manually with `M-x list-packages`.

`C-c f` finds a project file, `C-c p` opens project commands and
`C-c TAB` completes at point. Install uv for the Python shell, clangd for
C/C++ and rust-analyzer for Rust. External themes and integrations that
required other archives, including Rustic, Bazel and Terraform mode, are
omitted.

Run the offline checks with `emacs -Q --batch -l tests.el`.
