function imgpop() {
    # @darwinonly
    imgcat =(pngpaste -)
}

function maccy-paste-images {
    : "usage: maccy-paste-images [n=1]
Save the most recently copied n images from Maccy to the current directory."

    local home="${HOME}" nightdir="${NIGHTDIR}"
    local db="${home}/Library/Containers/org.nightmachinary.YMaccy/Data/Library/Application Support/Maccy/Storage.sqlite"
    if ! test -e "${db}" ; then #: YMaccy, our fork, is not in use on this Mac
        db="${home}/Library/Containers/org.p0deje.Maccy/Data/Library/Application Support/Maccy/Storage.sqlite"
    fi

    if (( $# > 1 )) ; then
        ecerr "$0: expected at most one image count"
        return 2
    fi
    if ! isDarwin ; then
        ecerr "$0: Maccy is available only on macOS"
        return 1
    fi

    if isSSH ; then
        if ! bshEndpoint='' brishz-alive-p ; then
            ecerr "$0: BrishGarden is unavailable; start it from a local GUI session"
            return 1
        fi
        bshEndpoint='' brishz_binary=y brishz python3 \
            "${nightdir}/python/maccy_paste_images.py" "${1-1}" "${db}" "${PWD}"
        return $?
    fi

    ensure-cmd python3 @RET

    command python3 "${nightdir}/python/maccy_paste_images.py" "${1-1}" "${db}" "${PWD}"
}
