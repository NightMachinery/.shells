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
if ((${+commands[npm]})) ; then
    #: `npm root -g' is <prefix>/lib/node_modules, and npm's default prefix is
    #: the directory above its bin/, so derive it without running npm. Asking
    #: npm goes through memoi-eval and thus redis, which can be down for the
    #: startup sessions and which sandboxed agent shells cannot reach: every
    #: zsh they started printed "Could not connect to Redis". Only a prefix
    #: set by hand (env or ~/.npmrc) still asks npm.
    typeset -g h_env_npm_root="${commands[npm]:h:h}/lib/node_modules"
    if [[ -z "${NPM_CONFIG_PREFIX-}${npm_config_prefix-}" && -d "${h_env_npm_root}" ]] \
        && ! [[ -r ~/.npmrc && "$(<~/.npmrc)" == *prefix* ]] ; then
        add-path NODE_PATH "${h_env_npm_root}"
    else
        add-path NODE_PATH "$(memoi_skiperr=y memoi-eval npm root -g)"
    fi
    unset h_env_npm_root

    ##: I don't know about these:
    # re 'add-path NODE_PATH' '/usr/local/lib/node_modules/' '/usr/lib/nodejs' '/usr/lib/node_module' '/usr/share/javascript'
    # silence eval "add-path NODE_PATH /home/linuxbrew/.linuxbrew/Cellar/node/(^node_modules*/)#/node_modules"
    ##
fi
###
