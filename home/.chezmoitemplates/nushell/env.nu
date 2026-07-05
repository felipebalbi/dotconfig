# Managed by chezmoi.

# rio is the default terminal everywhere.
$env.TERMINAL = "rio"

{{ if eq .chezmoi.os "darwin" -}}
# macOS GUI/login shells often lack Homebrew's bin dirs; ensure brew-installed
# tools (starship, zoxide, eza, ...) resolve in nushell sessions.
$env.PATH = ($env.PATH | prepend ["/opt/homebrew/bin" "/opt/homebrew/sbin" "/usr/local/bin"] | uniq)

{{ end -}}
{{ if eq .chezmoi.os "linux" -}}
# Intel/Altera Quartus Prime (altera_lite) CLI tools. Linux-only — altera_lite is
# not installed on macOS/Windows. bash also sets this (see dot_bashrc); this entry
# covers nu sessions not descended from a bash login shell.
$env.PATH = ($env.PATH | prepend "/home/balbi/altera_lite/25.1std/quartus/bin" | uniq)

{{ end -}}
# ghcup-installed GHC / cabal / HLS live under ~/.ghcup/bin (macOS and Linux).
# The tilde must be expanded explicitly — nushell does not expand ~ inside PATH
# list entries, so a literal "~/.ghcup/bin" would never resolve.
$env.PATH = ($env.PATH | prepend ("~/.ghcup/bin" | path expand --no-symlink) | uniq)

# rustup/cargo-installed toolchains and binaries live under ~/.cargo/bin. Nushell
# never sources ~/.cargo/env (a POSIX sh script), so cargo/rustc/rustup must be
# added here. Tilde is expanded explicitly for the same reason as ghcup above.
$env.PATH = ($env.PATH | prepend ("~/.cargo/bin" | path expand --no-symlink) | uniq)

# Pre-generate prompt/integration scripts into nushell's autoload dir.
# Files in this dir are sourced automatically on the next shell launch.
let autoload_dir = ($nu.data-dir | path join "vendor" "autoload")
mkdir $autoload_dir

if (which starship | is-not-empty) {
    starship init nu | save --force ($autoload_dir | path join "starship.nu")
}

if (which zoxide | is-not-empty) {
    zoxide init nushell | save --force ($autoload_dir | path join "zoxide.nu")
}
