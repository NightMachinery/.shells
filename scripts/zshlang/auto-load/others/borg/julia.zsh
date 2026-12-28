##
function backup-borg {
    # Dependency Injection: Allow overriding the target user and source directory.
    local me_tlg="${borg_backup_me_tlg:-$me_tlg}"
    local source_dir="${borg_backup_source_dir:-$HOME/.borg}"

    # Check for required commands before proceeding.
    whence fd &>/dev/null @TRET
    whence zip &>/dev/null @TRET
    whence tsendf &>/dev/null @TRET

    # Validate that essential configuration is present.
    if [[ -z "$me_tlg" ]]; then
        ecerr "Error: Target Telegram user (\$me_tlg or \$borg_backup_me_tlg) is not set."
        return 1
    fi
    if [[ ! -d "$source_dir" ]]; then
        ecerr "Error: Source directory '$source_dir' not found."
        return 1
    fi

    # The owner's own logins and API keys stay out of the zip; other people's keys, which they
    # gave to the bots, are kept. Without the owner's ids nothing can be told apart: no backup.
    local admins_file="${borg_admins_file:-$HOME/.config/borg/julia-admins}"
    local owner_ids=("${(@f)$(command grep -oE '^[0-9]+' "$admins_file" 2>/dev/null)}")
    owner_ids=(${owner_ids:#})
    if (( ${#owner_ids} == 0 )); then
        ecerr "Error: No owner ids in '$admins_file'."
        return 1
    fi
    whence sqlite3 &>/dev/null @TRET

    local excludes=(
        # Logins of the owner and of the bots
        --exclude '/codex-pool' --exclude '/chatgpt-plan' --exclude '/redis-auth'
        # Added below, without the owner's keys
        --exclude '/llm_api_keys'
        # Can be made again, or are kept elsewhere
        --exclude '/wheels' --exclude '/tt_backups'
    )
    local id
    for id in "${owner_ids[@]}"; do
        excludes+=(--exclude "/antigravity/${id}")
    done

    # Create a temporary directory for the backup process.
    local tmp_dir
    tmp_dir="$(gmktemp -d)" @TRET

    # Ensure the temporary directory is cleaned up on exit or error.
    setopt localtraps
    trap 'trs-rm "$tmp_dir" || true' EXIT

    # Generate the zip file name with a timestamp for uniqueness.
    local timestamp
    timestamp="$(date +'%Y-%m-%d_%H%M%S')" @TRET
    local zip_filename="borg_backup_${timestamp}.zip"
    local zip_path="${tmp_dir}/${zip_filename}"

    # Create the zip archive by piping relative paths from fd directly into zip.
    # This is executed in a subshell to avoid changing the script's working directory
    # and to ensure the paths in the archive are relative.
    (
        cd "$source_dir" @RET

        # First, check if there are any files to back up to avoid creating an empty archive.
        # We capture the output of fd to test if it's empty.
        local file_list
        file_list="$(fd --type f --exclude 'log' --exclude '*.lock' "${excludes[@]}" .)" @TRET
        if [[ -z "$file_list" ]]; then
            # We are in a subshell, so `return` won't work as expected.
            # We exit with a special code that the parent can check.
            exit 127
        fi

        # dact var-show file_list

        # Pipe the verified file list directly to zip's stdin.
        # -q for quiet, -@ to read file list from stdin.
        # The zip_path must be absolute since we are in a different directory.
        ec "$file_list" | revaldbg zip "$zip_path" -@ @RET
    )
    # Check the exit code of the subshell.
    local subshell_ret=$?
    if (( subshell_ret == 127 )); then
        ecerr "Error: No files found to back up in '$source_dir'."
        return 1
    elif (( subshell_ret != 0 )); then
        ecerr "Error: Failed to create zip archive."
        return $subshell_ret
    fi

    local keys_db="llm_api_keys/llm_api_keys.db"
    if [[ -e "$source_dir/$keys_db" ]]; then
        command mkdir -p "$tmp_dir/${keys_db:h}" @RET
        command sqlite3 "$source_dir/$keys_db" ".backup '$tmp_dir/$keys_db'" @RET
        # By value, as someone else may use one of the owner's keys.
        # `secure_delete` and `VACUUM`: the deleted keys must not stay in the file's free pages.
        command sqlite3 -bail "$tmp_dir/$keys_db" "PRAGMA secure_delete=ON; DELETE FROM user_api_keys WHERE api_key IN (SELECT api_key FROM user_api_keys WHERE user_id IN (${(j:,:)owner_ids})); PRAGMA journal_mode=DELETE; VACUUM;" >/dev/null @RET
        ( cd "$tmp_dir" && command zip -q "$zip_path" "$keys_db" ) || return $?
    fi

    if bool "${borg_backup_dry_run:-}"; then
        command mv "$zip_path" "${borg_backup_dry_run_dir:-$PWD}/" @RET
        return 0
    fi

    # Send the created backup file via Telegram.
    tsendf "$me_tlg" "$zip_path" @RET
}
##
function mktemp-borg {
    local opts=()
    if isBorg ; then
        opts+=(--tmpdir="$PWD")
    fi

    gmktemp "${opts[@]}" "$@"
}
##
function jcolor {
    if isBorg ; then
        local content
        content="$(fnswap isColor true fnswap isOutTty true reval "$@" 2>&1)" @TRET

        local lc
        lc="$(ec $content | count-lines)" @TRET
        if (( lc <= 60 )) ; then
            ansi2img "$@"
        else
            jah "$@"
        fi
    else
         reval "$@" @RET
    fi
}
##
function borg-restart {
    ##
    reval-ec awaysh-sure tmux-session-restart julia
    ##
    # reval-ec brishz awaysh tmux-session-restart julia
    ##
}
alias reborg=borg-restart

function borg-restart-remote {
    reval-ec brishzr awaysh tmux-session-restart julia
}
##
jkey_expire=$((3600*24*60))
function jtokey() {
    local key="${1?Key required}" cmd="${2?Cmd required}" jjson="${3}" jjson_btn="${4}" jdata="${5}" jaction="${6}"

    cmd="$(redism hset "$key" cmd "$cmd")"
    jjson="$(redism hset "$key" jjson "$jjson")"
    jjson_btn="$(redism hset "$key" jjson_btn "$jjson_btn")"
    jdata="$(redism hset "$key" jdata "$jdata")"
    jaction="$(redism hset "$key" jaction "$jaction")"
    redism expire "$key" "$jkey_expire"
}
function jfromkey() {
    local key="${1?Key required}"

    local cmd jjson jdata
    cmd="${$(redism hget "$key" cmd):?Empty cmd}"
    jjson="$(redism hget "$key" jjson)"
    jjson_btn="$(redism hget "$key" jjson_btn)"
    jdata="$(redism hget "$key" jdata)"
    jaction="$(redism hget "$key" jaction)"
    silent redism expire "$key" "$jkey_expire" # this way used commands don't die

    local res="$(eval "$cmd" 2>&1)"
    arr0 "$res" "$jaction"
}
##
function jiarr() {
    if (( $#@ == 0 )) ; then
        set -- "${(@f)$(cat)}"
    fi

    local i results=()
    for i in $@ ; do
        results+="$(jq --null-input --compact-output --arg i "${i}" '{ tlg_title: $i, tlg_content: $i }')"
    done
    arrJ-noquote "$results[@]"
}
##
function html-escape-sed {
    in-or-args "$@" |
        gsed 's/&/\&amp;/g; s/</\&lt;/g; s/>/\&gt;/g; s/"/\&quot;/g; s/'"'"'/\&#39;/g' |
        cat-copy-if-tty
}

function html-escape-recode {
    in-or-args "$@" |
        recode ascii..html |
        cat-copy-if-tty
}

aliasfn html-escape html-escape-sed
aliasfn html-esc html-escape
aliasfn html-encode html-escape

function html-unescape-py {
    in-or-args "$@" |
        python3 -c 'import html, sys; [print(html.unescape(l), end="") for l in sys.stdin]' |
        cat-copy-if-tty
}

function html-unescape-recode {
    in-or-args "$@" |
        recode html..ascii |
        cat-copy-if-tty
}

function html-unescape-perl {
    in-or-args "$@" |
        perl -MHTML::Entities -le 'print decode_entities($string)' |
        cat-copy-if-tty
}

aliasfn html-unescape html-unescape-py
aliasfn html-decode html-unescape
##
function jigoo() {
    local query="$*"

    local goo_urls goo_titles goo_asbtracts goo_metadata
    silent @opts c 11 @ goo-g "$query" || return 1 # outputs in global vars
    local i r=() o
    for i in {1..${#goo_urls}} ; do
        # r+="$(readmoz_nosummary=y readmoz-md "$goo_urls[$i]" | jq --raw-input --slurp --null-input --compact-output --arg title "$goo_titles[$i]" 'inputs as $i | {"tlg_title": $title, "tlg_content": $i, "tlg_parsemode": "md"}')"
        o="<a href=\"$goo_urls[$i]\" ><b>$(<<<${goo_titles[$i]} html-esc)</b></a>"$'\n\n'"$(<<<${goo_abstracts[$i]} html-esc)"
        if [[ "$goo_metadata[$i]" =~ '\S' ]] ; then
            o+=$'\n\n'"<i>$(<<<$goo_metadata[$i] html-esc)</i>"
        fi
        r+="$(print -nr -- $o | jq --raw-input --slurp --null-input --compact-output --arg title "$goo_titles[$i]" 'inputs as $i | {"tlg_title": $title, "tlg_content": $i, "tlg_parsemode": "html"}')"
    done

    arrJ-noquote $r[@]
}
##
function jivid() {
    # j inline video
    local vids=( ./$~videoglob ) f url results=()
    for f in $vids[@] ; do
        url="$(jdl "$f")"
        results+="$(jq --null-input --compact-output --arg url "$url" --arg f "${f:t}" '{ tlg_title: $f , tlg_video: $url }')"
    done
    arrJ-noquote "$results[@]"
}
function jiy() {
    jee

    silent ymp4 "$@"
    jivid
    silent command rm *(N)
}
noglobfn jiy
##
function jpre() {
    # jrm
    eval "prefix-files $1:q ${jpredicate:-*(D.)}"
}
function jvoice() {
    jpre "voicenote-"
}
jvideo() jpre "videonote-"
aliasfn jvid jvideo
jdoc() jpre "fdoc-"
jstream() jpre "streaming-"
##
function jsummon() {
    mkdir -p ~/julia_tmp/
    local u=(*)
    mv "$u" ~/julia_tmp/
    grealpath -- ~/julia_tmp/"$u"
}

function junsummon() {
    \rm -r ~/julia_tmp
}

function jdlc {
    cp -r "$(last-modified ~/Downloads/)" ./
    jup
    # silence pushd ~/Downloads/
    # ge_ecdbg=y onlm get-dl-link
    # silence popd
}

function jdl-helper() {
    local input="$1" subdir="${jdl_subdir:-${jdl_d:-tmp}}"

    local my_home=~/
    if ! isServer ; then
        my_home=/home/"$lilf_user"
    fi

    local dest
    dest="${my_home}/Downloads/$subdir/${input:t}"
    if isServer ; then
        mkdir -p ~/Downloads/$subdir/ @TRET
        cp "$input" "$dest" @TRET

        get-dl-link "$dest" @TRET
        ec $'\n'
    else
         # @todoing
         reval-ec rsp-dl "$input" "${lilf_user}@${lilf_ip}:Downloads/${subdir}/" >&2 @TRET
         reval-ec brishzr get-dl-link "$dest" @TRET
    fi
}

function jdl() {
    jglob

    re jdl-helper "$@" | cat-copy-if-tty
}

function jdl-private() {
    jdl_subdir="private" jdl "$@"
}
##
jaaks() {
    jee
    aa "$@"
    local ag_f=(*)
    aget 'jks ; jup ../'
}

jks() {
    #ecdbg entering jks with jufile "$jufile"
    jglob  #jej
    #ecdbg trying to set orig
    local orig="$1" #(*)
    #ecdbg orig: "$orig"
    k2pdf-split "$orig"
    #ecdbg "trying to rm $orig"
    \rm "$orig"
    re p2ko *.pdf

    : "@example pkno @opts odpi 275 rtl y @ jks"
}
@opts-setprefix jks k2pdf
##
ensure-ju() {
    test -e "$jufile" || { ecerr "jufile doesn't exist"
                           return 1 }
    local files=(*)
    test -e "$files" || { ecerr "jufile error: $jufile"
                          return 1 }
}
##
function jmv {
    local dest="${*:-n_$jufile}"

    test -e "$jufile" && gmv -v "$jufile" "$dest"
}

function jrm {
    test -e "$jufile" && trs-rm "$jufile"
}
##
function jopus() {
    jglob
    local u="$1"
    ffmpeg -i "$u" -strict -2 "${u:r}.opus"
    command rm "$u"
    jvoice #actually unnecessary as Telegram sees most (size threshold probably) opus audio as voice messages:))
}
##
function jup() {
    local dest="${1:-./}"
    local files=(./**/*(.DN))
    if (( ${#files} == 0 )) ; then
        return 0
    fi

    reval-ec command mv --update "${files[@]}" "$dest"
}
##
function j-image-dl-google() {
    test "$1" = "-h" && {
        ec 'googleimagesdownload --keywords "Polar bears, baloons, Beaches" --limit 20
googleimagesdownload -k "Polar bears, baloons, Beaches" -l 20

--format svg
-co red : To use color filters for the images
-u <google images page URL> : To download images from the google images link
--size medium --type animated
--usage_rights labeled-for-reuse
--color_type black-and-white
--aspect_ratio panoramic
-si <image url> : To download images which are similar to the image in the image URL that you provided (Reverse Image search).
--specific_site example.com
'
        return
    }
    googleimagesdownload "$@" && jup
}

alias jimg='j-image-dl-google'
##
function tsox() {
    # @alt audiofx-sox
    silence ffmpeg -i "$1" "${1:r}".wav && sox "${1:r}".wav "${1:r}.$2" -G "${@:3}"
}
function vdsox() {
    local inp=(*)
    tsox "$inp" '2.wav' "$@" && silence swap-audio "$inp" "${inp:r}.2.wav" "${inp:r}.c.${inp:e}" && \rm -- ^*.c.${inp:e}
    silence jvideo
}
function vasox() {
    ## usage example:
    # vasox speed 1.3 : pitch 500 : reverb
    ##
    local inp=(*)
    tsox "$inp" 'c.mp3' "$@"
    \rm -- ^*.mp3
}
function vosox() {
    opusdec --force-wav * - 2> /dev/null | sox - "brave_n_failed.mp3" -G "$@"
    jrm
    silence jopus *
}
function vsox() {
    local inp=(*)
    sox "$inp" "${inp:r}_c.mp3" -G "$@"
}
##
function h_1jma() {
    local u="$(uuidgen)"
    local p=~/Downloads/"$u"/
    mkdir "$p"
    deluge-console add --move-path "$p" "$1"
    sleep "${jm_s:-300}"
    gcp --verbose -r "$p" .
}

function jma() {
    jee
    zargs --max-procs 60 -n 1 -- "$@" -- h_1jma
    jup
    dir2k
}
noglobfn jma
##
function ansi2html {
    command aha "$@" @RET
    ec "<head>
    <style>
     pre {
         white-space: pre-wrap;
         word-break: break-all;
     }
    </style>
</head>
"
}

function jah() {
    # ansi2html
    ##
    local dest="${jahout:-"${jd:-.}/$(<<<"$*" sd / _)".html}"

    color-force-env

    jahmode=y FORCE_INTERACTIVE=y reval "$@" 2>&1 | ansi2html > "${dest}" @RET

    ##
    # = | text_wrap_columns=${text_wrap_columns:-50} text-wrap=
    ##
}

function jahun() {
    # unbuffer needs expect
    jah ruu unbuffer "$@"
}
##
function ansi2img {
    color-force-env

    local tmp r
    tmp="$(gmktemp)" @TRET
    fnswap isColor true "$@" &> $tmp
    r=$?

    local out="${PWD}/ansi" # .000.png is added by deark
    assert sdbg deark -m ansiart -opt char:output=image $tmp -o $out @RET

    local out
    out=("${out}"*.png(.DN))

    assert re alpha2black "$out[@]" @RET # @idk why, but this causes the output image to be sent via Telegram without triggering our white padding

    assert sdbg trs-rm "$out[@]" @RET

    return $r
}
alias a2i='ansi2img'
##
jepubsplit() {
    jej
    jah dbg epubsplit $jufile
    rm $jufile
    dir2k
}
##
function jy() {
    # youtube-dl to gdrive
    local engine=("${jyE[@]:-y}")
    jee
    sout "$engine[@]" "$@"
    jrabbit="talks/$jrabbit" jdlrc *
    rm *
}
noglobfn jy

alias jys="jyE=ysmall jy"

function jyl() {
    # jylist
    ylist "$1" | jrabbit="${*[2,-1]}" inargsf re jys # re is needed to free up space
}
alifn jylist=jyl
noglobfn jyl jylist
##
function reval-2json() {
    local out="$(gmktemp)"
    local err="$(gmktemp)"
    FORCE_NONINTERACTIVE=y reval "$@" > "$out" 2> "$err"
    local ret=$?
    cat "$out" | jq --raw-input --slurp --null-input --arg ret "$ret" --slurpfile err <(cat "$err" | jq --raw-input .) 'inputs as $i | {"retcode": $ret, "stdout": $i, "stderr": $err}' # --compact-output
}

function reval-retcode {
    silent reval "$@"
    ec $?
}
##
function pdf-margins-add {
    jglob
    local input="${1}"
    assert-args input @RET
    local o="${1:r}_wm.${1:e}"

    command pdf-crop-margins -o "$o" -p 100 -a4 -300 -100 -300 -100 "$input"
}
aliasfn jpma pdf-margins-add
##
