{
  pkgs,
  ...
}:

{
  home.packages = with pkgs; [

    # ------------------------------------------------------------
    # Main Packages

    # System Management
    topgrade

    # System
    curl
    nh
    ## proc file system utilities
    psmisc
    ## Desktop clipboard management
    ### Wayland
    ### wl-clipboard
    ### X11 or XWayland
    xsel

    # Shell
    nushell
    nushellPlugins.polars
    ## Nushell formatter
    nufmt
    starship
    bat
    atuin
    carapace
    ### fzf optional dependency for yazi file search and editors
    fzf
    television
    ## rg optional for nvim and emacs frameworks
    ### rg optional dependency for yazi content search
    ripgrep

    # Fonts
    iosevka
    ## Doom Emacs
    ### GNU Core Utilities prefixed
    ### gls preferred by Emacs
    coreutils-prefixed
    ### Emacs fall back font
    ### symbola
    ### Default font
    jetbrains-mono
    ## Starship prompt, eza nerd font
    nerd-fonts.fira-code
    source-code-pro
    nerd-fonts.jetbrains-mono
    # File Management
    p7zip
    duf
    stow
    yazi
    kondo

    ## Version Control Systems
    lazygit
    worktrunk
    ### diff review
    delta
    tuicr

    # Web
    lynx

    # Productivity and Tasks
    todo-txt-cli
    gnumake
    # System and Monitors
    espanso
    ## Clean files
    bleachbit

    # Terminal
    zellij
    mprocs
    # Video, Music
    mpv
    ## Media, Sound, Volume control
    pavucontrol
    ## Former rust cargo installs
    dust
    eza
    ### zoxide optional dependency for yazi directory navigation
    zoxide
    # DevOps
    ## Containers
    podman
    ## Tools, Env
    ### Tool version manager
    ### asdf-vm
    mise
    ### Doom Emacs requirements
    emacs
    #### Emacs 31.1 no longer bundles ctags, use Univerval Ctags
    universal-ctags
    #### fd also yazi dependency for file search
    fd
    ## Other Editors
    neovim
    helix

    # Languages
    ## Language Servers installs, LSP, Linters
    ## https://github.com/helix-editor/helix/wiki/How-to-install-the-default-language-servers
    ## For integration with Emacs and Neovim language support
    tree-sitter
    ### Neovim Mason dependencies
    unzip

    ## C
    gcc

    ### Containers, Docker/Podman
    dockerfmt
    #### Older docker formatter, used by Doom Emacs
    dockfmt
    dockerfile-language-server

    ## Go lang
    go
    ### Go LSP
    gopls
    ### Go coding deps, See Doom Emacs Go module README
    ### godoc, goimports
    # gotools

    ## Help
    ### tldr in rust
    tealdeer
    ## Prettier formatter multi-language
    prettier
    ## English, Other Spoken Languages
    ### Prose English linter, spell check for Markdown, Org
    ### Used by Doom Emacs
    proselint
    (aspellWithDicts (
      dicts: with dicts; [
        en
      ]
    ))
    ### Grammer checker (US English)
    ### Language Tool
    #### Java version used by Emacs
    languagetool
    #### LSP used by Helix
    ltex-ls-plus

    ## JSON
    jq
    ### LSP used by Helix
    vscode-langservers-extracted

    ## Lua
    lua-language-server
    # luajitPackages.luarocks
    ## Markdown LSP
    marksman

    ## Nix
    ### Nix LSP
    nil
    ### Nix formatter
    nixfmt

    ## Java
    ### https://nixos.wiki/wiki/Java
    jdk

    ## JavaScript
    ### alias for LTS version configured in all-packages per https://nixos.wiki/wiki/Node.js
    nodejs
    ### Faster, security permissions JS runtime
    deno

    ### Package and version manager
    pnpm

    ## PlantUML
    plantuml
    graphviz

    ## pandoc
    ### Used in document conversion, Emacs exports
    pandoc

    ## PowerShell
    # powershell
    # powershell-editor-services

    ## Python
    python3
    uv
    ### Python LSP
    pyright
    ty
    ### Python formatter
    black
    ### Python linter
    ruff

    ## Rust
    ### Debugger for Rust / C / C++
    lldb
    ### Key components from rustup https://rust-lang.github.io/rustup-components-history/
    ### Defer to rustup based installs for:
    ### rustup after, run rustup default stable && rustup component add rust-analyzer
    #### Rust compiler, package and task management
    rustc
    cargo
    #### Rust Linter
    clippy
    #### Rust LSP
    rust-analyzer
    #### Rust formatter
    rustfmt

    ## Shell/Bash
    ### Bash LSP
    bash-language-server
    #### Shellcheck used by Emacs Flymake for shell scripts by default - Emacs 29.1
    shellcheck
    ### Shell formatter
    shfmt

    ## Terraform
    ### Terraform LSP
    terraform-ls
    ### Terraform Linter
    tflint

    ## toml
    taplo

    ## xml
    ### xml LSP
    lemminx
    ### xmllint - linter, format
    libxml2

    # Data Science, Artificial Intelligence
    opencode

    # Security
    proton-vpn-cli
    ## Files
    gnupg
    ### Password entry of gpupg
    pinentry-gnome3
    sops
    # veracrypt
    ## Anti-virus
    clamav

    # # It is sometimes useful to fine-tune packages, for example, by applying
    # # overrides. You can do that directly here, just don't forget the
    # # parentheses. Maybe you want to install Nerd Fonts with a limited number of
    # # fonts?
    # (nerdfonts.override { fonts = [ "FantasqueSansMono" ]; })

    # # You can also create simple shell scripts directly inside your
    # # configuration. For example, this adds a command 'my-hello' to your
    # # environment:
    # (writeShellScriptBin "my-hello" ''
    #   echo "Hello, ${config.home.username}!"
    # '')
  ];

}
