###
alias zsh-defer=''
##
if false ; then
    function path_check {
        #: This function can be used for debugging PATH corruption issues.
        local prefix="${*:-$0}"

        if [[ -z $ZSH_VERSION ]] ; then
            return 0
        fi

        if (($path[(I)/bin])) ; then
            echo "${prefix}: path is healthy"
        else
            echo "${prefix}: path is corrupt!"
        fi
    }
fi
##
function psource {
    #: @duplicateCode/9ae25a72d39d3e69299cc8b3eb6310c9
    ##
    if [[ -r "$1" ]]; then # -r: readable file
        source "$@"
    fi
}
##
function nightsh-load-zshenv {
    ZSH_PWD_CACHE=~/tmp/.zsh_pwd
    function zsh-pwd-save {
        if test -z "$HISTFILE" ; then
            return 0
        fi

        print -r -- $PWD > "$ZSH_PWD_CACHE"
    }
    function zsh-pwd-load {
        local d

        ##
        d="${ZSH_PWD}"
        unset ZSH_PWD
        ##

        if [[ "$d" == "MAGIC_KEEP_CURRENT" ]] ; then
            return 0
        fi

        if test -z "$d" ; then
            d="$(cat "$ZSH_PWD_CACHE" 2>/dev/null)" || return 0
        fi

        if test -d "$d" ; then
            cd -- "$d"
        fi
    }
    if [[ -o interactive ]] ; then
        zsh-pwd-load
    fi
    ##
    test -z "$ZSH_PROFILEME" || zmodload zsh/zprof # use zprof -c to reset counters
    # Does not profile internals of functions well.
    #
    # `ZSH_PROFILEME=y zsh -c 'zprof > ~/tmp/a'`
    #
    # Visualize:
    #  `zprof  | gprof2dot -f perf | dot -Tpng -o output.png`
    #  Did not work because of a unicode error :shrugs:
    ##
    # module_path+=( "/Users/evar/.zinit/mod-bin/zmodules/Src" )
    # zmodload zdharma/zplugin
    # Doesn't work with aliases
    ##
    # export disable_malice=''
    export disable_malice='y'
    export NIGHT_PERSONAL=y
    ##
    #: Run sudo by absolute path where it is there, so a `sudo' dropped into
    #: one of the user-writable PATH directories ahead of /usr/bin cannot
    #: capture the password. Defined before the library loads, so its
    #: functions get the path too. A plain alias (no trailing space): `sudo
    #: -kA cmd' and SUDO_ASKPASS behave as before. `command sudo' still
    #: searches PATH; [agfi:h-night-path-guard] warns if that ever differs.
    if [[ -x /usr/bin/sudo ]] ; then
        alias sudo=/usr/bin/sudo
        #: Interactive shells on a Mac with the Touch ID askpass installed:
        #: plain `sudo' asks through it (command shown, Touch ID, then the
        #: password dialog). Not over SSH, not in non-interactive shells
        #: (agents, BrishGarden), not where the helper is missing.
        if [[ -o interactive && -r "${HOME}/scripts/zshlang/sudo-touchid.zsh" ]] ; then
            source "${HOME}/scripts/zshlang/sudo-touchid.zsh" \
                && h-night-sudo-touchid-usable-p \
                && alias sudo=night-sudo-touchid
        fi
    fi
    ##

    source "$HOME/scripts/zshlang/load-first.zsh"
    typeset -g NIGHT_NO_EXPENSIVE
    isNotExpensive || {
        source ~/.shared.sh

        export HH_CONFIG=hicolor
        ##
        # export GERBIL_HOME="$(brew --cellar gerbil-scheme)" # @exorbitant
        if isDarwin ; then
            export GERBIL_HOME=/opt/homebrew/Cellar/gerbil-scheme
            #: not sure if this is even right
        fi
        ##
        # this is a TCL list https://wiki.tcl-lang.org/page/list , uses whitespace as sep
        #isLinux && export TCLLIBPATH=/usr/lib/x86_64-linux-gnu
        isLinux && export TCLLIBPATH="$TCLLIBPATH /home/linuxbrew/.linuxbrew/lib"
        isDarwin && export TCLLIBPATH="/usr/local/lib" # for expect to work
        ##
        typeset -g antibody_enabled=''
        if test -n "$antibody_enabled" ; then
            source <(antibody init)
            typeset -g ANTIBODY_HOME="$(antibody home)"
            typeset -g plugin_dir="$ANTIBODY_HOME"
        fi

        #: zinit and each plugin are pinned to a known commit, so a fresh host
        #: or a deleted checkout gets that commit, not whatever the author's
        #: default branch holds that day. zinit uses `ver' only when it clones a
        #: missing plugin: an existing checkout is loaded as it is and never
        #: moved at startup. To bump one, in its checkout: `git fetch', read
        #: `git log -p HEAD..origin/HEAD', `git checkout <sha>' (the newest commit
        #: at least 3 days old, per the install cooldown), and put the sha
        #: here. [agfi:zinit-pins-status] lists checkouts that differ from their pin.
        typeset -g night_zinit_self_pin=d7b10fcab51ea034aa7df5d241604b3e6bf46449
        typeset -gA night_zinit_pins=(
            mattmc3/zman 7867b0826cafbacda18b2abbb2a48ce10f230159
            mafredri/zsh-async ee1d11b68c38dec24c22b1c51a45e8a815a79756
            zdharma-continuum/zui 2af3eb45ecccbc603fb8372a87a1ae207abe8c64
            zdharma-continuum/fast-syntax-highlighting 4672ad5dd9ad68a7effc1476d65afb7c584ce2b3
            sindresorhus/pure cac55d0b531a0db72294c9bba9453dfa6374c59d
            unixorn/git-extra-commands 346df454cbe3133a81b708892c9e7f44670fc7c7
            zsh-users/zsh-autosuggestions 85919cd1ffa7d2d5412f6d3fe437ebdbeeec4fc5
            zsh-users/zsh-completions ab4cad280b8297730be8637edb74e0d3efe4ef4b
            MichaelAquilina/zsh-you-should-use 5f3d129864ee4505043d88c3486224f1d75b692e
            Aloxaf/fzf-tab 24105b15714bfec37989ed5c5b6e60f572253019
        )

        function zinit-start() {
            if [[ ! -f $HOME/.zinit/bin/zinit.zsh ]]; then
                print -P "%F{33}▓▒░ %F{220}Installing %F{33}DHARMA%F{220} Initiative Plugin Manager (%F{33}zdharma-continuum/zinit%F{220})…%f"
                command mkdir -p "$HOME/.zinit" && command chmod g-rwX "$HOME/.zinit"
                command git clone https://github.com/zdharma-continuum/zinit "$HOME/.zinit/bin" && \
                    command git -C "$HOME/.zinit/bin" checkout --quiet "${night_zinit_self_pin}" && \
                    print -P "%F{33}▓▒░ %F{34}Installation successful.%f%b" || \
                    print -P "%F{160}▓▒░ The clone has failed.%f%b"
            fi

            source "$HOME/.zinit/bin/zinit.zsh"
            autoload -Uz _zinit
            (( ${+_comps} )) && _comps[zinit]=_zinit

            typeset -g plugin_dir="$HOME/.zinit/plugins/"
        }

        function zinit-update() {
            local job_count="$1" # @optional

            zinit self-update
            zinit update --parallel $job_count
        }


        typeset -g zinit_enabled='y'
        if test -n "$zinit_enabled" ; then
            zinit-start
        fi

        function source-plugin() {
            if test -n "$source_plugin_skip" ; then
                return 0
            elif test -n "$antibody_enabled" ; then
                antibody bundle "$@"
            elif test -n "$zinit_enabled" ; then
                local pin="${night_zinit_pins[$1]}"
                if test -n "${pin}" ; then
                    zinit ice ver"${pin}"
                fi
                zinit light "$@"
            fi
        }

        function zinit-pins-status {
            : "usage: zinit-pins-status
Lists each pinned zinit plugin whose checkout is missing or not at its pin."
            local plugins_dir="${ZINIT[PLUGINS_DIR]:-${HOME}/.local/share/zinit/plugins}"
            local name dir head pin
            local -i drift=0
            for name in "${(@ko)night_zinit_pins}" "zinit" ; do
                if [[ "${name}" == zinit ]] ; then
                    dir="${HOME}/.zinit/bin"
                    pin="${night_zinit_self_pin}"
                else
                    dir="${plugins_dir}/${name//\//---}"
                    pin="${night_zinit_pins[${name}]}"
                fi
                if ! head="$(command git -C "${dir}" rev-parse HEAD 2>/dev/null)" ; then
                    print -r -- "missing  ${name} (${dir})"
                    drift=1
                elif [[ "${head}" != "${pin}" ]] ; then
                    print -r -- "differs  ${name}: at ${head[1,12]}, pinned ${pin[1,12]}"
                    drift=1
                fi
            done
            (( drift == 0 )) && print -r -- "all zinit pins match"
            return "${drift}"
        }

        typeset -g DISABLE_DEFER=y
        # Won't defer if not interactive or disabled explicitly
        if { [[ -o interactive ]] && test -z "$DISABLE_DEFER" } ; then
            unalias zsh-defer # @warn this is too late to affect the code already loaded
            source-plugin romkatv/zsh-defer
        fi

        function source-interactive-all() {
            source "$NIGHTDIR"/zshlang/interactive/first.zsh
            run-on-each source "$NIGHTDIR"/zshlang/interactive/auto-load/**/*(.)
            source "$NIGHTDIR"/zshlang/interactive/completions.zsh # needs to be semi-last
            typeset -g NIGHT_NO_EXPENSIVE
            NIGHT_NO_EXPENSIVE=y
        }

        function realpath2 {
            {
                test -e "$1" && grealpath -e -- "$1" || {
                    (( ${+commands[$1]} )) && grealpath -e -- "${commands[$1]}"
                } || {
                        local o
                        o="$(path-unabbrev "$1")" || return $?
                        test -e "$o" && grealpath -e -- "$o"
                    }
            } |
                    cat-copy-if-tty
            ##
            # -e, --canonicalize-existing: all components of the path must exist
            ##
        }
        function rp {
            realpath2 "$@"
        }
    }

    function nightsh-load-bash() {
        zsh-defer source "$NIGHTDIR"/bash/load-others.bash
    }

    function nightsh-basic-p() {
        test -n "$NIGHTSH_NO_AUTOLOAD_BASH"
    }

    if nightsh-basic-p ; then
        ## tests
        # `env-clean NIGHTSH_NO_AUTOLOAD_BASH=y zsh`
        # `time2 env-clean NIGHTSH_NO_AUTOLOAD_BASH=y zsh -c true` takes about 0.37
        ##
        function nsh() {
            nightsh-load-bash
            unfunction "$0"
        }
    else
        nightsh-load-bash
    fi

    if isKitty ; then
        function kitty-fix-path() {
            preexec_functions[$preexec_functions[(i)kitty-fix-path]]=()
            source ~/.shared.sh
            if (( ${+functions[h-night-path-guard]} )) ; then
                h-night-path-guard
            fi
        }
        preexec_functions+=kitty-fix-path
    fi
}
###
nightsh_private_first=~/.nightsh_private_first

if test -e "$nightsh_private_first" && ! source "$nightsh_private_first" ; then
    function nsh() {
        nightsh-load-zshenv
        nightsh-load-bash
        unfunction "$0"
    }
else
    nightsh-load-zshenv
fi

function nightsh-load-local-last() {
    if [ -e ~/.localScripts ] ; then
        re psource ~/.localScripts/**/*.zsh(ND)
    fi
    psource "$HOME/.privateShell"
}


nightsh-load-local-last

