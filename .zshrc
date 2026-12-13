#: Claude Code builds its shell snapshot by sourcing this file and dumping
#: every function into a file that each of its commands sources *after*
#: .zshenv. .zshenv already loads the library fresh for every command, so the
#: dump only replaced current functions, options and aliases with their
#: session-start copies. Give it none of them (`emulate -R zsh' leaves only
#: zsh's defaults, which the dump omits), and skip this file's interactive
#: setup. The aliases .zshenv defines reach commands because
#: [agfi:unalias] skips the snapshot's opening `unalias -a'. The ZERR trap goes
#: first: it calls a function this removes. See
#: =~/scripts/docs/claude-code-shell.md=.
if [[ -n "${CLAUDECODE:-}" && "${SNAPSHOT_FILE:-}" == */shell-snapshots/snapshot-* ]] ; then
    trap - ZERR
    unfunction -m '*'
    unalias -m '*'
    unalias -s -m '*'
    emulate -R zsh
    return 0
fi
###
# @perf zshrc takes a lot of time (2s?). Most of these seem to be from compinit. Hard to profile these as their second runs are lighter.
###
function nightsh-load-zshrc() {
  bicon_force_plugins=y
  ###
  terminfo-set-auto
  ### OMZ config (no longer loaded)
  DEFAULT_USER="evar"
  # If you come from bash you might have to change your $PATH.
  # export PATH=$HOME/bin:/usr/local/bin:$PATH

  # Set name of the theme to load. Optionally, if you set this to "random"
  # it'll load a random theme each time that oh-my-zsh is loaded.
  # See https://github.com/robbyrussell/oh-my-zsh/wiki/Themes
  # ZSH_THEME="robbyrussell"
  # ZSH_THEME="oppa-lana-style"
  # ZSH_THEME="powerlevel9k/powerlevel9k"

  # Set list of themes to load
  # Setting this variable when ZSH_THEME=random
  # cause zsh load theme from this variable instead of
  # looking in ~/.oh-my-zsh/themes/
  # An empty array have no effect
  # ZSH_THEME_RANDOM_CANDIDATES=( "robbyrussell" "agnoster" )

  # Uncomment the following line to use case-sensitive completion.
  # CASE_SENSITIVE="true"

  # Uncomment the following line to use hyphen-insensitive completion. Case
  # sensitive completion must be off. _ and - will be interchangeable.
  # HYPHEN_INSENSITIVE="true"

  # Uncomment the following line to disable bi-weekly auto-update checks.
  # DISABLE_AUTO_UPDATE="true"

  # Uncomment the following line to change how often to auto-update (in days).
  # export UPDATE_ZSH_DAYS=13

  # Uncomment the following line to disable colors in ls.
  # DISABLE_LS_COLORS="true"

  # Uncomment the following line to disable auto-setting terminal title.
  # DISABLE_AUTO_TITLE="true"

  # Uncomment the following line to enable command auto-correction.
  # ENABLE_CORRECTION="true"

  # Uncomment the following line to display red dots whilst waiting for completion.
  # COMPLETION_WAITING_DOTS="true"

  # Uncomment the following line if you want to disable marking untracked files
  # under VCS as dirty. This makes repository status check for large repositories
  # much, much faster.
  # DISABLE_UNTRACKED_FILES_DIRTY="true"

  # Uncomment the following line if you want to change the command execution time
  # stamp shown in the history command output.
  # The optional three formats: "mm/dd/yyyy"|"dd.mm.yyyy"|"yyyy-mm-dd"
  # HIST_STAMPS="mm/dd/yyyy"

  # Would you like to use another custom folder than $ZSH/custom?
  # ZSH_CUSTOM=/path/to/new-custom-folder

  # Which plugins would you like to load? (plugins can be found in ~/.oh-my-zsh/plugins/*)
  # Custom plugins may be added to ~/.oh-my-zsh/custom/plugins/
  # Example format: plugins=(rails git textmate ruby lighthouse)
  # Add wisely, as too many plugins slow down shell startup.
  # plugins=(git git-extras lein pip sbt scala screen sprunge sudo vi-mode redis-cli)
  plugins=(git git-extras)
  isDarwin && plugins+=(osx)
  # export ZSH=~/.oh-my-zsh
  # source $ZSH/oh-my-zsh.sh # @retiredperf this takes ~2.5s

  # User configuration

  # export MANPATH="/usr/local/man:$MANPATH"

  # You may need to manually set your language environment
  # export LANG=en_US.UTF-8

  # Preferred editor for local and remote sessions
  # if [[ -n $SSH_CONNECTION ]]; then
  #   export EDITOR='vim'
  # else
  #   export EDITOR='mvim'
  # fi

  # Compilation flags
  # export ARCHFLAGS="-arch x86_64"

  # ssh
  # export SSH_KEY_PATH="~/.ssh/rsa_id"

  # Set personal aliases, overriding those provided by oh-my-zsh libs,
  # plugins, and themes. Aliases can be placed here, though oh-my-zsh
  # users are encouraged to define aliases within the ZSH_CUSTOM folder.
  # For a full list of active aliases, run `alias`.
  #
  # Example aliases
  # alias zshconfig="mate ~/.zshrc"
  # alias ohmyzsh="mate ~/.oh-my-zsh"
  ###

  source-plugin 'mattmc3/zman'

  zsh-defer psource /usr/local/opt/git-extras/share/git-extras/git-extras-completion.zsh

  ## vi-mode (forked from OMZ)
  # Updates editor information when the keymap changes.
  function zle-keymap-select() {
    zle reset-prompt
    zle -R
  }

  # Ensure that the prompt is redrawn when the terminal size changes.
  TRAPWINCH() {
    zle &&  zle -R
  }

  zle -N zle-keymap-select
  zle -N edit-command-line


  ### vim
  if true ; then
    # if false ; then
    set -o vi
    bindkey -v

    # allow v to edit the command line (standard behaviour)(does not work for @me? It opens emacs ...)
    autoload -Uz edit-command-line
    bindkey -M vicmd 'v' edit-command-line
  else
    # usable but noticably slow
    # https://github.com/jeffreytse/zsh-vi-mode
    export ZVM_LAZY_KEYBINDINGS=false
    source-plugin jeffreytse/zsh-vi-mode
    ZVM_LAZY_KEYBINDINGS=false
    ZVM_LINE_INIT_MODE=$ZVM_MODE_INSERT
    ZVM_VI_HIGHLIGHT_BACKGROUND='#c2e4ff'
    # ZVM_INSERT_MODE_CURSOR=$ZVM_CURSOR_BEAM
    # ZVM_NORMAL_MODE_CURSOR=$ZVM_CURSOR_BLOCK
    ZVM_INSERT_MODE_CURSOR=$ZVM_CURSOR_USER_DEFAULT
    # ZVM_NORMAL_MODE_CURSOR=$ZVM_CURSOR_BLINKING_BLOCK # doesn't blink
    ZVM_NORMAL_MODE_CURSOR=$ZVM_CURSOR_UNDERLINE
    ZVM_OPPEND_MODE_CURSOR=$ZVM_CURSOR_UNDERLINE
    # config needed:
    # * need to use hooks to load ctrl-r (fzf) and other conflicts https://github.com/jeffreytse/zsh-vi-mode#execute-extra-commands
  fi
  ###
  # allow ctrl-p, ctrl-n for navigate history (standard behaviour)
  bindkey '^P' up-history
  bindkey '^N' down-history

  # allow ctrl-h, ctrl-w, ctrl-? for char and word deletion (standard behaviour)
  bindkey '^?' backward-delete-char
  bindkey '^h' backward-delete-char
  bindkey '^w' backward-kill-word

  # allow ctrl-a and ctrl-e to move to beginning/end of line
  bindkey '^a' beginning-of-line
  bindkey '^e' end-of-line

  # if mode indicator wasn't setup by theme, define default
  if [[ "$MODE_INDICATOR" == "" ]]; then
    MODE_INDICATOR="%{$fg_bold[red]%}<%{$fg[red]%}<<%{$reset_color%}"
  fi

  function vi_mode_prompt_info() {
    echo "${${KEYMAP/vicmd/$MODE_INDICATOR}/(main|viins)/}"
  }

  # define right prompt, if it wasn't defined by a theme
  if [[ "$RPS1" == "" && "$RPROMPT" == "" ]]; then
    RPS1='$(vi_mode_prompt_info)'
  fi
  ##
  #This doesn't work. I have no idea why.
  bindkey -M viins ‘ii’ vi-cmd-mode
  bindkey -v

  bindkey '^[^M' self-insert-unmeta # You can use self-insert-unmeta to bind Alt+Return to insert a literal newline without accepting the command

  #: self-insert-unmeta causes ={=, =}= to not be escaped when typed in the middle of, e.g., a URL. I don't understand why this happens. My guess is that one of my plugins is hooking into =self-insert= to insert the escape, but =self-insert-unmeta= is not hooked.
  #: self-insert-unmeta: Insert a character into the buffer after stripping the meta bit and  converting ^M to ^J.
  bindkey '\{' self-insert-unmeta
  bindkey '\}' self-insert-unmeta
  ##
  # start typing + [Up-Arrow] - fuzzy find history forward
  if [[ "${terminfo[kcuu1]}" != "" ]]; then
    autoload -U up-line-or-beginning-search
    zle -N up-line-or-beginning-search
    bindkey "${terminfo[kcuu1]}" up-line-or-beginning-search
    bindkey "^[[A" up-line-or-beginning-search  #: up-arrow
    bindkey "^[p" up-line-or-beginning-search
    bindkey "^[k" up-line-or-beginning-search
  fi
  # start typing + [Down-Arrow] - fuzzy find history backward
  if [[ "${terminfo[kcud1]}" != "" ]]; then
    autoload -U down-line-or-beginning-search
    zle -N down-line-or-beginning-search
    bindkey "${terminfo[kcud1]}" down-line-or-beginning-search
    bindkey "^[[B" down-line-or-beginning-search  #: down-arrow
    bindkey "^[n" down-line-or-beginning-search
    bindkey "^[j" down-line-or-beginning-search
  fi

  ##
  #: @duplicateCode/d16e08e2e9c09107a804763c564d69f6
  #: Kitty
  bindkey '^[[1;3D' backward-word # alt-left
  bindkey '^[[1;3C' forward-word # alt-right

  bindkey '^[/' forward-word # alt-/

  bindkey '^[h' backward-word  #: alt-h
  bindkey '^[l' forward-word  #: alt-j
  #: Terminal.app
  bindkey '^[b' backward-word # alt-left
  bindkey '^[f' forward-word # alt-right
  ### iTerm Integration
  alias it2attention=~/.iterm2/it2attention
  alias it2check=~/.iterm2/it2check
  alias it2copy=~/.iterm2/it2copy
  alias it2dl=~/.iterm2/it2dl
  alias it2getvar=~/.iterm2/it2getvar
  alias it2setcolor=~/.iterm2/it2setcolor
  alias it2setkeylabel=~/.iterm2/it2setkeylabel
  alias it2ul=~/.iterm2/it2ul
  alias it2universion=~/.iterm2/it2universion
  ###
  function zle-enable-url-quote {
    # @warn this also quotes if you're pasting in quotes, which obviously ruins the result
    autoload -Uz url-quote-magic
    zle -N self-insert url-quote-magic
    autoload -Uz bracketed-paste-magic
    zle -N bracketed-paste bracketed-paste-magic
  }
  zle-enable-url-quote # @warn needs to be before stuff like syntax highlighters
  ##
  source-plugin mafredri/zsh-async
  zsh-defer source-plugin zdharma-continuum/zui

  # re source "$NIGHTDIR"/zshlang/personal/aliases.zsh "$NIGHTDIR"/bash/auto-load/aliases.bash #To make them have priority. # Sth makes zsh reload all aliases, which breaks `ialiases`.

  # autoload -U deer
  # zle -N deer
  # bindkey '\ek' deer

  if isExpensive ; then
    unsetopt correct_all

    fpath=(~/.zsh.d/ $fpath[@])

    #: -C skips compaudit, the security check that stats every directory in
    #: $fpath looking for ones writable by other users. It measured 0.50s of a
    #: 4.4s startup on the CIS servers, where $fpath sits on NFS and each stat
    #: is a network round trip.
    #:
    #: What we give up: if someone could write into an fpath directory, they
    #: could plant a completion function that runs as us. On the CIS boxes the
    #: relevant directories are ours and mode 700 (stage 00), and $HOME is 711,
    #: so the check has nothing to find. Rerun `compaudit' by hand after adding
    #: a new completion source from outside.
    autoload -Uz compinit && compinit -C # @heavy: was >0.35s with the audit
    autoload -U +X bashcompinit && bashcompinit
    zmodload -i zsh/complist
    _comp_options+=(globdots)
  fi

  source-interactive-all

  ## fzf zsh integration (obsolete, as we now use fzf-tab
  # # sth in .zshrc overrides these so ...
  # export FZF_BASE="${$(ge_no_ec=y realpath2 fzf):h:h}/shell"
  # # ecdbg "FZF_BASE: $FZF_BASE"
  # test -d "$FZF_BASE" && {
  #     # ecdbg fzf loaded
  #     re source "$FZF_BASE"/*.zsh
  #     export FZF_COMPLETION_TRIGGER=''
  #     bindkey '^T' fzf-completion
  #     bindkey '^I' expand-or-complete
  #     bindkey '^[[Z' fzf-completion #Shift+Tab
  # }
  ##
  function fzf-history-widget() {
    # copied from fzf zsh integration
    local selected num
    setopt localoptions noglobsubst noposixbuiltins pipefail no_aliases 2> /dev/null

    local query
    # query="${(qqq)LBUFFER}"
    query="${LBUFFER}"
    query="$(fz-createquery ${=query})"
    # note that if we want to use C-r to find sth, we can activate from the start and start typing, but if we have already written a command and want to check it in C-r, quoting is necessary
    #
    # @tradeoff --no-sort

    selected=( $(fc -rl 1 | perl -ne 'print if !$seen{($_ =~ s/^\s*[0-9]+\s+//r)}++' |
                   FZF_DEFAULT_OPTS="--height ${FZF_TMUX_HEIGHT:-70%} $FZF_DEFAULT_OPTS -n2..,.. --no-sort --tiebreak=index --bind=ctrl-r:toggle-sort $FZF_CTRL_R_OPTS +m" fz --query="$query") )
    local ret=$?
    if [ -n "$selected" ]; then
      num=$selected[1]
      if [ -n "$num" ]; then
        zle vi-fetch-history -n $num
      fi
    fi
    zle reset-prompt
    return $ret
  }
  zle     -N   fzf-history-widget

  bindkey '^R' fzf-history-widget # C-r
  ##
  # allow ctrl-r to perform backward search in history
  # bindkey '^r' history-incremental-search-backward
  #

  zle -N fr_zle
  bindkey '^[[Z' fr_zle_deus # shift+tab
  zle -N fr_zle_deus
  bindkey '^[\t' fr_zle # alt+tab

  zle -N clipboard-fz-widget
  bindkey '^p' clipboard-fz-widget
  ##

  # zsh-defer psource ~/Library/Preferences/org.dystroy.broot/launcher/bash/br
  ##
  # source-plugin intelfx/pure
  #: No background `git fetch' in whatever directory a shell opens: a fetch
  #: contacts the remotes through the repo's own config (core.sshCommand,
  #: credential helpers), untrusted clones included. The ⇡⇣ arrows
  #: still compare against the last fetch you ran yourself.
  typeset -g PURE_GIT_PULL=0
  source-plugin sindresorhus/pure
  #: pure falls back to `who -m' when $SSH_CONNECTION is empty, but macOS keeps
  #: utmpx rows of SSH sessions that died uncleanly, so a local tab reusing such
  #: a tty showed `user@host' and exported PROMPT_PURE_SSH_CONNECTION to its
  #: children. Trust only isSSH. See =~/scripts/docs/utmpx-stale-ssh.md=.
  #: Pure since 2026-02 shows `user@host' when psvar[13] is set (once, at setup);
  #: older pure read prompt_pure_state[username]. Clear both.
  if (( ${+prompt_pure_state} )) && ! isSSH && (( UID != 0 )) \
      && ! prompt_pure_is_inside_container ; then
    prompt_pure_state[username]=''
    psvar[13]=''
    unset PROMPT_PURE_SSH_CONNECTION
  fi

  bella_zsh_disable1=''
  function prompt_pure_check_cmd_exec_time () {
    # Obviously, we are abusing pure's private API here :D We can achieve the same using the preexec and precmd hooks, but reusing this seems cheaper
    integer elapsed
    (( elapsed = EPOCHSECONDS - ${prompt_pure_cmd_timestamp:-$EPOCHSECONDS} ))
    typeset -g prompt_pure_cmd_exec_time=
    (( elapsed > ${PURE_CMD_MAX_EXEC_TIME:-5} )) && {
      prompt_pure_human_time_to_var $elapsed "prompt_pure_cmd_exec_time"
    }

    if (( elapsed > ${BELL_EXEC_TIME:-5} )) ; then
      bella-zsh-gateway
    fi
    bella_zsh_disable1=''
    ##
  }
  chpwd_functions=(${chpwd_functions[@]} zsh-pwd-save)
  if bool "$ZDIRS_ENABLED" ; then
    chpwd_functions+="z-add-pwd"
  fi
  ##
  # source-plugin denysdovhan/spaceship-prompt
  # source-plugin Tarrasch/zsh-bd
  # source-plugin Tarrasch/zsh-colors
  # source-plugin Vifon/deer
  zsh-defer source-plugin unixorn/git-extra-commands

  ##
  # zsh-defer source-plugin zdharma-continuum/zzcomplete # binds C-f, ^F
  # does not support light themes https://github.com/zdharma/zzcomplete/issues/1
  ##

  if test -n "$bicon_force_plugins" || ! isBicon ; then
    ##
    export ZSH_AUTOSUGGEST_USE_ASYNC=y # idk if export is necessary
    zsh-defer source-plugin zsh-users/zsh-autosuggestions

    typeset -g ZSH_AUTOSUGGEST_STRATEGY
    ZSH_AUTOSUGGEST_STRATEGY=(history completion)
    ZSH_AUTOSUGGEST_BUFFER_MAX_SIZE=200 # default is unlimited

    if isKitty ; then
      ZSH_AUTOSUGGEST_HIGHLIGHT_STYLE="fg=#000000"
    else
      # ZSH_AUTOSUGGEST_HIGHLIGHT_STYLE="fg=#ff00ff,bg=cyan,bold,underline"
    fi
    ##
  fi
  silent unalias =
  # source-plugin zsh-users/zsh-syntax-highlighting
  source-plugin zsh-users/zsh-completions #undeferable
  ##
  YSU_MESSAGE_POSITION="after"
  YSU_MESSAGE_FORMAT="$(tput setaf 1)found %alias_type for %command: %alias$(tput sgr0)"
  YSU_MODE=ALL #BESTMATCH or ALL
  YSU_IGNORED_ALIASES=("g" "ll" "o")
  source-plugin "MichaelAquilina/zsh-you-should-use"

  function _check_aliasfns() { # @dep/private
    local typed="$1"
    local expanded="$2"

    local found_aliases
    found_aliases=()
    local best_match=""
    local best_match_value=""
    local key
    local value

    # Find alias matches
    for key in "${(@k)aliases_fn}"; do
        value="${aliases_fn[$key]}"

        # Skip ignored aliases
        if [[ ${YSU_IGNORED_ALIASES[(r)$key]} == "$key" ]]; then
            continue
        fi

        if [[ "$typed" = "$value" || \
              "$typed" = "$value "* ]]; then

        # if the alias longer or the same length as its command
        # we assume that it is there to cater for typos.
        # If not, then the alias would not save any time
        # for the user and so doesn't hold much value anyway
        if [[ "${#value}" -gt "${#key}" ]]; then
            found_aliases+="$key"
        fi
        fi
    done

    # Print result matches based on current mode
    for key in ${(@ok)found_aliases}; do
      value="${aliases_fn[$key]}"
      ysu_message "alias_fn" "$value" "$key"
    done

    if [[ -n "$found_aliases" ]]; then
        _check_ysu_hardcore
    fi
  }

  add-zsh-hook preexec _check_aliasfns
  ##

  ##
  # source-plugin djui/alias-tips # incompatible with our own alias module
  # export ZSH_PLUGINS_ALIAS_TIPS_EXCLUDES="_ ll vi"
  # export ZSH_PLUGINS_ALIAS_TIPS_REVEAL_EXCLUDES=(_ ll vi)
  # alias revealaliases='export ZSH_PLUGINS_ALIAS_TIPS_REVEAL=1'
  ##

  ###
  function zle-print-dots() {
    # toggle line-wrapping off and back on again
    [[ -n "$terminfo[rmam]" && -n "$terminfo[smam]" ]] && echoti rmam
    # print -Pn "%{%F{red}......%f%}"
    print -Pn "%{%F{green}...%f%}"
    [[ -n "$terminfo[rmam]" && -n "$terminfo[smam]" ]] && echoti smam
  }
  function zle-complete-with-dots() {
    zle-print-dots
    ##
    # This expands variables and globs if possible, else it auto-completes:
    # zle expand-or-complete
    ##
    # zle fzf-tab-complete # causes infinite loop
    ##
    zle complete-word
    ##
    zle redisplay
  }
  zle -N zle-complete-with-dots
  bindkey "^I" zle-complete-with-dots #: TAB

  bindkey '^[/' expand-or-complete #: Alt+/ for normal Zsh completion (to bypass fzf tab completion)

  function zle-expand {
    zle expand-word
    # zle redisplay #: @bug does not syntax-color
  }
  zle -N zle-expand
  bindkey "^_" zle-expand #: Ctrl-/ C-/
  ##
  FZTAB_OPTS=(
    --color=light # needed, as fzf-tab overrides the colors, so we need to re-override them
    -i # case-insensitive (as opposed to smart-case)
    # --height='${FZF_TMUX_HEIGHT:=75%}'
    # --sync # did not solve the weird fzf bug
  )
  function fztab-bang-escape {
    #: Zsh's completion drops the backslash of a typed =\!= from PREFIX (it
    #: keeps =\ =), but fzf-tab shows candidates shell-quoted (=a\!b=). So
    #: the query =a!= matched nothing, a leading =!le= became fzf's negation,
    #: and inserting it back gave a live history =!=. Escape every =!= once.
    local s="${1//\\!/!}"
    print -r -- "${s//!/\\!}"
  }
  function fztab-query-to-word {
    #: fzf-tab inserts the query fzf prints (with =compadd -Q=) when nothing is
    #: selected: print-query (Alt-Enter), or Enter with no match. That query is
    #: in fzf syntax (=fz-createquery= turned the typed =fo\ = into =fo\\ =), so
    #: inserting it verbatim turned =fo\ = into =fo\\=. Map it back to shell text.
    local q="$1" q_generated="$2" q_typed="$3"
    if [[ "$q" == "$q_generated" ]] ; then
      #: Query not edited in fzf: give back exactly what was typed.
      print -r -- "$q_typed"
      return 0
    fi

    #: Edited: decode fzf's syntax. Only =\ = is an escape (a literal space);
    #: unescaped spaces separate terms. The candidates fzf-tab shows are
    #: shell-quoted, so each decoded term is already shell text.
    local sep=$'\x1f' term
    local -a terms=() words=()
    terms=(${(s: :)${q//\\ /${sep}}})
    for term in "${terms[@]}" ; do
      term="${term//${sep}/ }"
      if ! fzf-exact-p ; then
        term="${term#\'}" #: the exact-match marker =fz-createquery= adds
      fi
      words+="$(fztab-bang-escape "$term")"
    done
    print -r -- "${(j: :)words}"
  }
  function fztab {
    ##
    local arg query='' query_typed='' print_query_p=''
    local -a opts=()
    for arg in "$@" ; do
        if [[ "$arg" =~ '^(?:--query|-q)=(.*)' ]] ; then
          query_typed="$(fztab-bang-escape "${match[1]}")"
          query="$(fz-createquery "$query_typed")" @TRET

          opts+="--query=${query}"
        else
          [[ "$arg" == --print-query ]] && print_query_p=y
          opts+="$arg"
        fi
    done

    if [[ -z "$print_query_p" ]] ; then
      command fzf "${opts[@]}" "$FZTAB_OPTS[@]"
      return $?
    fi

    #: Line 1 of the output is the query; translate it back to shell text.
    local out ret=0
    out="$(command fzf "${opts[@]}" "$FZTAB_OPTS[@]")" || ret=$?
    local -a out_lines=("${(@f)out}")
    out_lines[1]="$(fztab-query-to-word "${out_lines[1]}" "$query" "$query_typed")"
    print -rl -- "${out_lines[@]}"
    return $ret

    # fnswap isI true ugfz "$@" "$FZTAB_OPTS[@]" ""
    ##
    # Do NOT use --exit-0 or in macOS you will not be able to start typing before the fzf window opens
    # fzf_mru_context= fzf-gateway  "$@" "$FZTAB_OPTS[@]"

    # Check out /Users/evar/Library/Caches/antibody/https-COLON--SLASH--SLASH-github.com-SLASH-Aloxaf-SLASH-fzf-tab/lib/-ftb-fzf to see how this is run
  }
  # zstyle ':fzf-tab:*' print-query alt-enter # this is the default
  zstyle ':fzf-tab:*' fzf-command fztab
  zstyle ':fzf-tab:*' use-fzf-default-opts yes # fzf-tab since 2024 hides FZF_DEFAULT_OPTS (our shift-up/down select bindings) unless asked
  # zstyle ':fzf-tab:*' fzf-command fzf
  zstyle ':completion:*' format '[%d]' # enables groups
  zstyle ':fzf-tab:*' switch-group ',' '.'
  zstyle ':fzf-tab:*' prefix ''
  zstyle ':fzf-tab:*' default-color $'\033[38;5;24m'
  #: Always open fzf on TAB. When the candidates share a prefix longer than the
  #: typed word, fzf-tab otherwise only inserts that prefix (it skips fzf
  #: whenever =compstate[insert]= ends in "unambiguous"). =menu yes= makes zsh
  #: ask for menu insertion instead. It is scoped to fzf-tab's own run
  #: (=IN_FZF_TAB=), so Alt+/ (plain zsh completion) still inserts the prefix
  #: rather than the first match.
  zstyle -e ':completion:*' menu '(( IN_FZF_TAB )) && reply=(yes)'
  #: Start fzf's query from what was typed, not from the candidates' shared
  #: prefix (the default is =prefix input first=).
  zstyle ':fzf-tab:*' query-string input
  ##
  FZF_TAB_GROUP_COLORS=(
    $'\033[38;5;24m' $'\033[32m' $'\033[33m' $'\033[35m' $'\033[31m' $'\033[38;5;27m' $'\033[36m' \
      $'\033[38;5;100m' $'\033[38;5;98m' $'\033[91m' $'\033[38;5;80m' $'\033[92m' \
      $'\033[38;5;214m' $'\033[38;5;165m' $'\033[38;5;124m' $'\033[38;5;120m'
  )
  # FZF_TAB_GROUP_COLORS=()
  # for i in {1..16} ; do
  #     # FZF_TAB_GROUP_COLORS+="$(colorfg 10 255 10)"
  #     FZF_TAB_GROUP_COLORS+=$'\033[38;5;19m'
  # done
  zstyle ':fzf-tab:*' group-colors $FZF_TAB_GROUP_COLORS
  ##

  source-plugin Aloxaf/fzf-tab # should come after all tab keybindings
  ## fzf-tab has abandoned this API
  # fzf-tab-partial-and-complete() {  # @overrides
  #     if [[ $LASTWIDGET = 'fzf-tab-partial-and-complete' ]]; then
  #         fzf-tab-complete
  #     else
  #         zle complete-word
  #     fi
  # }
  # # zle -N fzf-tab-partial-and-complete
  # bindkey '^I' fzf-tab-partial-and-complete
  ##
  fzf_tab_complete_code="${functions[fzf-tab-complete]}"
  fzf-tab-complete() { # @overrides
    per2en-buffer
    if [[ "$out_sym2983387" == per ]] ; then
      input-lang-set en
    fi
    eval "$fzf_tab_complete_code"
  }
  ##
  zstyle -d ':completion:*' special-dirs # to not show ./ and ../
  # https://unix.stackexchange.com/a/14231/282382
  # to make tab work on empty line
  zstyle ':completion:*' insert-tab false
  ##
  # zstyle ':completion:*' matcher-list '+m:{a-zA-Z}={A-Za-z}' '+r:|[._-]=* r:|=*' 'r:|?=** m:{a-z\-}={A-Z\_}' '+l:|=* r:|=*'
  zstyle ':completion:*' matcher-list 'r:|?=** m:{a-z\-}={A-Z\_}' '+l:|=* r:|=*'

  # use `zstyle ':completion:*' matcher-list '' '+m:{a-zA-Z}={A-Za-z}' '+r:|[._-]=* r:|=*' '+l:|=* r:|=*'` if you don't want to see the case-insesitive results if there are case-sensitive results. In general, it seems that the matches stop at the first rule that produces at least one match.

  # See:
  # https://superuser.com/questions/415650/does-a-fuzzy-matching-mode-exist-for-the-zsh-shell
  # http://zsh.sourceforge.net/Doc/Release/Completion-System.html
  # http://zsh.sourceforge.net/Doc/Release/Completion-Widgets.html#Completion-Matching-Control
  # These are general rules that make the completion system match better:
  # '+m:{a-zA-Z}={A-Za-z}' adds case-insensitivity.
  # '+r:|[._-]=* r:|=*' allows for partial completion before ., _ or -, e.g. f.b -> foo.bar.
  # '+l:|=* r:|=*' allows for completing on the left side of the written text, e.g. bar -> foobar)
  # 'r:|?=** m:{a-z\-}={A-Z\_}' full flex completion (abc => ABraCadabra)
  ##
  # (( $+commands[cod] )) && source <(command cod init $$ zsh | sd '\bcod\b' 'command cod')
  # https://github.com/dim-an/cod/issues/24
  ###
  if test -n "$bicon_force_plugins" || ! isBicon ; then
    zsh-defer source-plugin zdharma-continuum/fast-syntax-highlighting #: should be last
  fi
  # zsh-defer source-plugin zdharma-continuum/zbrowse # ^b # should be after fast-syntax, idk why but errors out otherwise
  ##
  # DISABLE_AUTO_TITLE="true" # disables omz setting the title
  omz_termsupport_precmd () {
    # @omz adds this to precmd_functions
    if [[ "$DISABLE_AUTO_TITLE" == true ]]
    then
      return
    fi
    tty-title "${PWD:t}"
  }
  precmd_functions+=(omz_termsupport_precmd)
  prompt_pure_set_title() true # disables pure setting the title

  precmd_functions+=(h-postmsg) #: This needs to be after the prompt precmd hook
  ###
  # https://stackoverflow.com/a/14634437/1410221
  function per2en-buffer() {
    out_sym2983387=en
    ## perf
    # `BUFFER="ahjaha ah  isi s s" fnswap zle true time2 cmd-modifier`
    # `BUFFER="زjhhhhhhhhhhhhhhhhhhhhhhhhhhhhhhhhhhhhhhhhhhhhhhhhhhhhhhhhhhhhhhhhhhhhhhhhhhhhhhjhhibjhiuutybyiyyhbbhgdryahjaha ah  isi s s" fnswap zle true time2 cmd-modifier`
    ##
    if [[ "$persian_exc_chars" == *"${BUFFER[1]:-A}"* ]] ; then
      BUFFER="$(ecn "$BUFFER" | per2en)"
      out_sym2983387=per
    fi
  }
  ##
  function cmd-modifier-rtl() {
    # @bug pollutes history
    # @warn `sbb | rtl...` redirects the stdout so you'll lose your normal stdout
    # @warn the piping forks the process and so you can no longer affect the main shell's state.
    if ! [[ "${BUFFER}" =~ ';\s*$' || "${BUFFER}" == *(rtl-off|rtl_reshaper_rs)* ]] ; then
      BUFFER+=" | rtl_reshaper_rs"
    fi
  }
  function rtl-on() {
    CM_RTL_MODE=y
  }
  function rtl-off() {
    CM_RTL_MODE=''
  }
  ##
  function cmd-modifier {
    per2en-buffer
    test -n "$CM_RTL_MODE" && cmd-modifier-rtl
    zle accept-line
  }
  zle -N cmd-modifier-widget  cmd-modifier
  function cmd-modifier-on {
    bindkey '^J' cmd-modifier-widget
    bindkey '^M' cmd-modifier-widget
  }
  function cmd-modifier-off {
    bindkey '^J' accept-line
    bindkey '^M' accept-line
  }
  cmd-modifier-on
  ZSH_AUTOSUGGEST_CLEAR_WIDGETS+=cmd-modifier-widget
  ###
  ## https://github.com/zsh-users/zsh-autosuggestions/issues/351
  # This speeds up pasting w/ autosuggest
  # https://github.com/zsh-users/zsh-autosuggestions/issues/238
  pasteinit() {
    OLD_SELF_INSERT=${${(s.:.)widgets[self-insert]}[2,3]}
    zle -N self-insert url-quote-magic # I wonder if you'd need `.url-quote-magic`?
  }

  pastefinish() {
    zle -N self-insert $OLD_SELF_INSERT
  }
  zstyle :bracketed-paste-magic paste-init pasteinit
  zstyle :bracketed-paste-magic paste-finish pastefinish

  # https://github.com/zsh-users/zsh-autosuggestions/issues/351
  ZSH_AUTOSUGGEST_CLEAR_WIDGETS+=(bracketed-paste)
  ###
  #: @duplicateCode/45bbd05f7d0f9bc5430c373273772f1a
  # remove '/' from word chars. Affects C-w, alt-left, alt-right, etc
  WORDCHARS="${WORDCHARS/=/}"
  WORDCHARS="${WORDCHARS/\//}|'"
  WORDCHARS="${WORDCHARS/\#/}"
  WORDCHARS="${WORDCHARS/\./}"
  WORDCHARS="${WORDCHARS/\-/}"
  WORDCHARS="${WORDCHARS/\_/}"
  # WORDCHARS="${WORDCHARS/\|/}"
  WORDCHARS+='ضصثقفغعهخحجچشسیبلاتنمکگظطزرذدپو۱۲۳۴۵۶۷۸۹۰'

  function backward-kill-word2 {
    #: LBUFFER contains multi-line commands as a complete string, with =\n= for the linebreaks.
    if [[ "$LBUFFER" =~ '^((?:\n|.)*?)\s+$' ]] ; then
      LBUFFER="${match[1]}"
    else
      #: If you want to customize WORDCHARS per function:
      local WORDCHARS="${WORDCHARS}"
      zle backward-kill-word
    fi
  }
  zle -N backward-kill-word2
  bindkey '^W' backward-kill-word2 # C-w
  bindkey '^[^?' backward-kill-word2 # alt-backspace alt-delete
  ###
  # psource $HOME/.shellfishrc
  ##
  if isGrayfur ; then
    # somehow, we need to do this to make the PATH ordering correct
    source ~/.shared.sh
  fi
  ##
  # psource ~/.xsh # @futureCron remove me if unused
  ###
  function h-night-path-guard {
    : "Warns in one line when a security-critical command resolves outside the system bin dirs."
    #: About a hundred user-writable directories come before /usr/bin in PATH,
    #: so a package that drops a `sudo' or `gpg' into one of them would win in
    #: every shell. Detection only: nothing is blocked. Forks nothing:
    #: `whence -p' and `=cmd' stop at the first hit, while reading $commands
    #: would hash all of PATH.
    #: A shim we keep on purpose is allowed only while it resolves to the same
    #: file as the command of the same name in an allowed directory: today
    #: ~/bin/git (Homebrew's git) and ~/bin/ssh (/usr/bin/ssh, ahead of
    #: Homebrew's). See "Security hardening" in setup/bootstrap/README.org.
    emulate -L zsh
    local -a allowed_dirs=( /usr/bin /bin /usr/sbin /sbin /opt/homebrew/bin /usr/local/bin /home/linuxbrew/.linuxbrew/bin )
    local -a shims=( "${HOME}/bin/git" "${HOME}/bin/ssh" )
    local -a found bad=()
    local cmd p d ok candidate
    for cmd in sudo su ssh ssh-add gpg git security passwd login ; do
      whence -p -- "${cmd}" > /dev/null || continue
      found=( =${cmd} )
      p="${found[1]}"
      (( ${allowed_dirs[(Ie)${p:h}]} )) && continue
      ok=''
      if (( ${shims[(Ie)${p}]} )) ; then
        for d in "${allowed_dirs[@]}" ; do
          candidate="${d}/${cmd}"
          if [[ -e "${candidate}" && "${p:A}" == "${candidate:A}" ]] ; then
            ok=y
            break
          fi
        done
      fi
      [[ -n "${ok}" ]] || bad+=( "${cmd}=${p}" )
    done
    if (( ${#bad} )) ; then
      print -ru2 -- "night: security-critical command outside the system bin dirs: ${bad[*]} (see 'Security hardening' in ~/scripts/setup/bootstrap/README.org)"
    fi
  }
  #: Kitty fixes PATH just before the first command ([agfi:kitty-fix-path]),
  #: which runs the guard itself after the fix.
  if ! (( ${preexec_functions[(Ie)kitty-fix-path]} )) ; then
    h-night-path-guard
  fi
  ###
  rcLoaded='loading' # Do NOT export this, or `exec zsh` will inherit it
  zsh-defer typeset -g rcLoaded='yes'

  # tty-statusbar-enable
  isdefined bell-zsh-start && inbg bell-zsh-start || true
}
###
if nightsh-basic-p || { test -e "$nightsh_private_first" && ! source "$nightsh_private_first" } ; then
        function nsh() {
            nightsh-load-zshenv
            nightsh-load-bash
            nightsh-load-zshrc
            unfunction "$0"
        }
else
    nightsh-load-zshrc
fi
