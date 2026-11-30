###
export NVM_DIR="$HOME/.nvm"
function nvm-load {
    #: @duplicateCode/eb63d30fe4c6efdc000acf16a3875bc6
    ##
    local p
    for p in ~/.nvm_load "/opt/homebrew/opt/nvm/nvm.sh" ; do
        if [ -s "$p" ] ; then
            source "$p"
        fi
    done

    if proxy-auto-p ; then
        pxaify-fn nvm
    fi
}
##
function h-npm-global-root {
    : "usage: h-npm-global-root [NPM]
Sets REPLY to what \`npm root -g' prints, without running npm: shell startup
then needs neither npm nor memoi-eval's redis, which can be down for the
startup sessions and which sandboxed agent shells cannot reach (every zsh they
started printed \"Could not connect to Redis\"). Fails when only npm can tell:
a prefix set by hand, in the environment, ~/.npmrc or a global npmrc."
    emulate -L zsh -o extendedglob
    local npm="${1:-${commands[npm]}}" prefix rc line
    REPLY=''
    [[ -n "${npm}" && -z "${NPM_CONFIG_PREFIX-}${npm_config_prefix-}" ]] || return 1
    #: The global root is <prefix>/lib/node_modules. Packagers name the prefix
    #: in npm's builtin npmrc, beside its package.json: Homebrew and Linuxbrew
    #: their own root, Debian and Ubuntu's apt npm /usr/local. Without one,
    #: npm's default is the directory above its bin/ (nvm, NodeSource).
    rc="${npm:A:h:h}/npmrc"
    if [[ -r "${rc}" ]] ; then
        for line in "${(@f)$(<"${rc}")}" ; do
            [[ "${line}" == [[:space:]]#prefix[[:space:]]#=[[:space:]]#(#b)(*[^[:space:]])[[:space:]]# ]] \
                && prefix="${match[1]}"
        done
    fi
    if [[ -z "${prefix}" ]] ; then
        prefix="${npm:h:h}"
        [[ -d "${prefix}/lib/node_modules" ]] || return 1
    fi
    for rc in ~/.npmrc /etc/npmrc "${prefix}/etc/npmrc" ; do
        [[ -r "${rc}" && "$(<"${rc}")" == *prefix* ]] && return 1
    done
    REPLY="${prefix}/lib/node_modules"
}

if ((${+commands[npm]})) ; then
    if h-npm-global-root ; then
        add-path NODE_PATH "${REPLY}"
    else
        add-path NODE_PATH "$(memoi_skiperr=y memoi-eval npm root -g)"
    fi

    ##: I don't know about these:
    # re 'add-path NODE_PATH' '/usr/local/lib/node_modules/' '/usr/lib/nodejs' '/usr/lib/node_module' '/usr/share/javascript'
    # silence eval "add-path NODE_PATH /home/linuxbrew/.linuxbrew/Cellar/node/(^node_modules*/)#/node_modules"
    ##
fi
###
