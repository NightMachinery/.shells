###
function curl-ip-nodns {
    assert-args lilf_ip @RET

    reval-ec env-clean curl --resolve lilf.ir:80:"$lilf_ip" --resolve lilf.ir:443:"$lilf_ip" https://lilf.ir/
}

function curl-ip {
    bella_zsh_disable1

    local opts
    opts=( --progress-bar --retry 120 --retry-delay 1 "$@" )

    local jq_opts=()
    if isColorTty ; then
        jq_opts+='--color-output'
    fi

    pbcopy "$(gq curl "$opts[@]" https://checkip.amazonaws.com)"

    #: Not through `reval-ec': it echoes the whole command, token included, to
    #: stderr. `curl-bearer' keeps the token out of curl's argv as well.
    local -a ipinfo_cmd=(command curl)
    if test -n "${ipinfo_api_token}" ; then
        ipinfo_cmd=(curl-bearer "${ipinfo_api_token}")
    fi

    local res res_json
    if bool "${ipinfo:-y}" && res="$("${ipinfo_cmd[@]}" "$opts[@]" https://ipinfo.io)" && res_json="$(ec $res | serr jq -e "$jq_opts[@]" .)" ; then
        ec $res_json

    else # ipinfo blocks Iranian IPs
        local ip
        ip="$(reval-ec curl "$opts[@]" https://checkip.amazonaws.com)" @RET
        ec "$ip"
        ip-geolocate "$ip" @RET
        ##
        # ec $res | html2text
    fi
}
alias ci='curl-ip'
# socks5h resolves hostname through proxy (I think). It's faster for my youtube test reqs:
# curl -x socks5h://127.0.0.1:1081 -o /dev/null -w %{url_effective}  'https://www.youtube.com/'
# curl -x http://127.0.0.1:1087 -o /dev/null -w %{url_effective}  'https://www.ipinfo.io/'
# curl -x socks5h://172.17.0.1:1081 -o /dev/null -w %{url_effective}  'https://www.ipinfo.io'
# curl -x http://172.17.0.1:1087 -o /dev/null -w %{url_effective}  'https://www.ipinfo.io/'
# time2 brishzr curl -o /dev/null -w %{url_effective}  'https://www.youtube.com/watch?v=5X5v7vRYQjc&list=PL-uRhZ_p-BM7dYrgeHz4r3u74L9xwyXmL'
# time2 curl -x socks5h://127.0.0.1:1078 -o /dev/null -w %{url_effective}  'https://www.ipinfo.io/'

aliasfn citeias curl-ip -x 'socks5h://10.2.32.28:10808'
aliasfn ci20 curl-ip -x 'socks5h://127.0.0.1:1020'
aliasfn ci30 curl-ip -x 'socks5h://127.0.0.1:1030'
aliasfn ci31 curl-ip -x 'socks5h://127.0.0.1:1031'
aliasfn ci35 curl-ip -x 'socks5h://127.0.0.1:1035'
aliasfn ci2035 curl-ip -x 'http://127.0.0.1:2035'
aliasfn ci40 curl-ip -x 'socks5h://127.0.0.1:1040'
aliasfn ci2040 curl-ip -x 'http://127.0.0.1:2040'
aliasfn ci41 curl-ip -x 'socks5h://127.0.0.1:1041'
aliasfn ci2041 curl-ip -x 'http://127.0.0.1:2041'
aliasfn ci50 curl-ip -x 'socks5h://127.0.0.1:1050'
aliasfn ci2050 curl-ip -x 'http://127.0.0.1:2050'
aliasfn ci51 curl-ip -x 'socks5h://127.0.0.1:1051'
aliasfn ci2051 curl-ip -x 'http://127.0.0.1:2051'
aliasfn ci60 curl-ip -x 'socks5h://127.0.0.1:1060'
aliasfn ci62 curl-ip -x 'socks5h://127.0.0.1:1062'
aliasfn ci2062 curl-ip -x 'http://127.0.0.1:2062'

aliasfn ci66 curl-ip -x 'http://127.0.0.1:2066'
# aliasfn ci66 curl-ip -x 'socks5h://127.0.0.1:1066'
aliasfn ci2066 curl-ip -x 'http://127.0.0.1:2066'

aliasfn ci70 curl-ip -x 'socks5h://127.0.0.1:1070'
aliasfn ci2070 curl-ip -x 'http://127.0.0.1:2070'
aliasfn ci75 curl-ip -x 'socks5h://127.0.0.1:1075'
aliasfn ci2075 curl-ip -x 'http://127.0.0.1:2075'
aliasfn ci78 curl-ip -x 'socks5h://127.0.0.1:1078'
aliasfn ci79 curl-ip -x 'socks5h://127.0.0.1:1079'
aliasfn ci80 curl-ip -x 'socks5h://127.0.0.1:1080'
aliasfn ci2080 curl-ip -x 'http://127.0.0.1:2080'
aliasfn ci7085 curl-ip -x 'socks5h://127.0.0.1:7085'
aliasfn ci10886 curl-ip -x 'socks5h://127.0.0.1:10886'
aliasfn ci10808 curl-ip -x 'socks5h://127.0.0.1:10808'
aliasfn ci20808 curl-ip -x 'http://127.0.0.1:20808'
aliasfn ci10809 curl-ip -x 'http://127.0.0.1:10809'
aliasfn ci81 curl-ip -x 'socks5h://127.0.0.1:1081'
aliasfn ci82 curl-ip -x 'socks5h://127.0.0.1:1082'
aliasfn ci2082 curl-ip -x 'http://127.0.0.1:2082'
aliasfn ci3067-socks curl-ip -x 'socks5h://127.0.0.1:3067'
aliasfn ci3067 curl-ip -x 'http://127.0.0.1:3067'

aliasfn ci83 curl-ip -x 'http://127.0.0.1:2083'

# aliasfn ci89 curl-ip -x 'socks5h://127.0.0.1:1089'
aliasfn ci89 curl-ip -x 'http://127.0.0.1:2089'
aliasfn ci2089 curl-ip -x 'http://127.0.0.1:2089'

aliasfn ci90 curl-ip -x 'socks5h://127.0.0.1:1090'
aliasfn ci2090 curl-ip -x 'http://127.0.0.1:2090'
aliasfn ci91 curl-ip -x 'socks5h://127.0.0.1:1091'
aliasfn ci92 curl-ip -x 'socks5h://127.0.0.1:1092'
aliasfn ci93 curl-ip -x 'socks5h://127.0.0.1:1093'
aliasfn ci2093 curl-ip -x 'http://127.0.0.1:2093'
aliasfn ci94 curl-ip -x 'socks5h://127.0.0.1:1094'
aliasfn ci95 curl-ip -x 'socks5h://127.0.0.1:1095'
aliasfn ci195 curl-ip -x 'socks5h://127.0.0.1:1195'
aliasfn ci3095 curl-ip -x 'socks5h://127.0.0.1:3095'
aliasfn ci96 curl-ip -x 'socks5h://127.0.0.1:1096'
aliasfn ci2096 curl-ip -x 'http://127.0.0.1:2096'
aliasfn ci3096 curl-ip -x 'http://127.0.0.1:3096'
aliasfn ci97 curl-ip -x 'socks5h://127.0.0.1:1097'
aliasfn ci2097 curl-ip -x 'http://127.0.0.1:2097'
aliasfn ci6097 curl-ip -x 'http://127.0.0.1:6097'
aliasfn ci98 curl-ip -x 'socks5h://127.0.0.1:1098'
aliasfn ci2098 curl-ip -x 'http://127.0.0.1:2098'
aliasfn ci99 curl-ip -x 'socks5h://127.0.0.1:1099'

aliasfn ci18000 curl-ip -x 'socks5h://127.0.0.1:18000'
aliasfn ci18001 curl-ip -x 'socks5h://127.0.0.1:18001'

aliasfn ci87 curl-ip -x 'http://127.0.0.1:1087'
aliasfn ci88 curl-ip -x 'http://127.0.0.1:2088'
aliasfn ci2088 curl-ip -x 'http://127.0.0.1:2088'

aliasfn ci5080 curl-ip -x 'socks5h://127.0.0.1:5080'
aliasfn ci5081 curl-ip -x 'socks5h://127.0.0.1:5081'
aliasfn ci6081 curl-ip -x 'http://127.0.0.1:6081'

aliasfn ci9081 curl-ip -x 'socks5h://127.0.0.1:9081'
aliasfn ci9087 curl-ip -x 'http://127.0.0.1:9087'

aliasfn ci14000-socks curl-ip -x 'socks5h://127.0.0.1:14000'
##
function h-curl-ip-iran {
    local opts=("$@")
    local url="${curl_ip_iran_url}" json_p=n

    local jq_opts=()
    if isColorTty ; then
        jq_opts+='--color-output'
    fi

    url="${url:-https://www.aypi.ir/?json=}" json_p=y
    # url="${url:-https://www.zoomit.ir}"

    reval-ec curl '--progress-bar' '--retry' '120' '--retry-delay' '1' "${opts[@]}" "${url}" | {
        if bool "${json_p}" ; then
            command jq -e "$jq_opts[@]" . || true
        else
            cat
        fi |
            rtl-reshaper-streaming
    }
}

aliasfn ci-iran h-curl-ip-iran -x 'socks5h://127.0.0.1:1050'
aliasfn ci-iran50 h-curl-ip-iran -x 'socks5h://127.0.0.1:1050'
##
aliasfn myip-httpbin curlm https://httpbin.org/ip
aliasfn myip-amazon curlm https://checkip.amazonaws.com
aliasfn myip-ipify curlm https://api.ipify.org
#: ipify does not return location, but you can its IP output as JSON with `"https://api.ipify.org?format=json"`.

function myip-wtf {
    curlm https://myip.wtf/json "$@" | command jq .
}

function myip-ipapi {
    curlm "https://ipapi.co/json/" "$@" | command jq .
}

function myip-ipinfo {
    local -a curl_secret_headers_cmd=(curlm)
    curl-bearer "${ipinfo_api_token}" https://ipinfo.io/ip "$@"
}
##
# opendns sometimes returns wrong results, but it is slightly faster
alias myip-opendns='dig +short myip.opendns.com @208.67.222.222' # @resolver1.opendns.com
alias myip4-opendns='dig @resolver4.opendns.com myip.opendns.com +short -4'
alias myip6-opendns='dig @resolver1.ipv6-sandbox.opendns.com AAAA myip.opendns.com +short -6'

function myip-dnstoys {
    dig '+short' ip @dns.toys | gtr -d '"'
}
##
function myip-google1 {
    dig TXT +short o-o.myaddr.l.google.com @ns1.google.com | gtr -d '"'
}
function myip-google {
    # `hyperfine 'dig TXT +short o-o.myaddr.l.google.com @8.8.8.8' 'dig TXT +short o-o.myaddr.l.google.com @8.8.4.4'`
    dig TXT +short o-o.myaddr.l.google.com @8.8.4.4 | rg --only-matching --replace '$1' '"edns0-client-subnet (.*)/\d+"'
}
##
function myip-cloudflare {
    dig @1.1.1.1 ch txt whoami.cloudflare +short | gtr -d '"'
}

function myip-stun {
    # servers: http://olegh.ftp.sh/public-stun.txt https://gist.github.com/mondain/b0ec1cf5f60ae726202e
    {
        # stunclient stun.stunprotocol.org
        stunclient 64.233.163.127 19302 # stun1.l.google.com 972.6 ms ± 218.9 ms
    } | rg --only-matching --replace='$1' 'Mapped address:\s+([^:]*):'
}

function myip-linux {
    # @serveronly ? https://apple.stackexchange.com/questions/93533/how-to-obtain-the-external-ipv4-address-via-terminal
    hostname -I | awk '{print $1}'
}

function myip {
    # these are all slow in Iran. If we could find some bloody Iranian service ...
    # https://iranwebmaster.net/t/ip/260
    
    if isServer ; then
        myip-linux
    else
        myip-google
    fi
}
aliasfn ip-get myip
##
# @fast Akamai approximate; not reliable for isIran.
# NOTE: This returns only an approximate IP from your block,
# but has the benefit of working with private DNS proxies.
function myipa-akami {
    dig +short TXT whoami.ds.akahelp.net | rg --only-matching --replace '$1' '"(\d+[^"]+)"'
}
##
# ❯ hyperfine 'dig TXT +short o-o.myaddr.l.google.com @216.239.34.10' 'dig TXT +short o-o.myaddr.l.google.com @8.8.8.8' 'dig TXT +short o-o.myaddr.l.google.com @ns2.google.com'
# Benchmark #1: dig TXT +short o-o.myaddr.l.google.com @216.239.34.10
#   Time (mean ± σ):      1.019 s ±  0.660 s    [User: 2.5 ms, System: 5.3 ms]
#   Range (min … max):    0.365 s …  2.448 s    10 runs

# Benchmark #2: dig TXT +short o-o.myaddr.l.google.com @8.8.8.8
#   Time (mean ± σ):     791.0 ms ± 567.4 ms    [User: 2.6 ms, System: 5.5 ms]
#   Range (min … max):   236.1 ms … 1653.2 ms    10 runs

# Benchmark #3: dig TXT +short o-o.myaddr.l.google.com @ns2.google.com
#   Time (mean ± σ):     950.6 ms ± 475.9 ms    [User: 3.3 ms, System: 8.3 ms]
#   Range (min … max):   435.6 ms … 1538.6 ms    10 runs
##
# hyperfine --warmup 5 'curl https://checkip.amazonaws.com' 'curl https://ipinfo.io/ip' 'dig +short myip.opendns.com @resolver1.opendns.com' 'dig TXT +short o-o.myaddr.l.google.com @ns1.google.com'
# Benchmark #1: curl http://checkip.amazonaws.com
#   Time (mean ± σ):      1.934 s ±  0.245 s    [User: 9.1 ms, System: 10.7 ms]
#   Range (min … max):    1.576 s …  2.334 s    10 runs

# Benchmark #2: curl https://ipinfo.io/ip
#   Time (mean ± σ):      1.947 s ±  0.401 s    [User: 27.6 ms, System: 13.6 ms]
#   Range (min … max):    1.235 s …  2.731 s    10 runs

# Benchmark #3: dig +short myip.opendns.com @resolver1.opendns.com
#   Time (mean ± σ):     949.8 ms ± 491.8 ms    [User: 3.0 ms, System: 8.3 ms]
#   Range (min … max):   391.7 ms … 1564.9 ms    10 runs

# Benchmark #4: dig TXT +short o-o.myaddr.l.google.com @ns1.google.com
#   Time (mean ± σ):      1.473 s ±  1.686 s    [User: 2.8 ms, System: 7.8 ms]
#   Range (min … max):    0.509 s …  6.208 s    10 runs
##
# hyperfine 'dig @1.1.1.1 ch txt whoami.cloudflare +short' 'dig TXT +short o-o.myaddr.l.google.com @8.8.4.4'

# Benchmark #1: dig @1.1.1.1 ch txt whoami.cloudflare +short
#   Time (mean ± σ):     771.0 ms ± 484.4 ms    [User: 2.6 ms, System: 5.6 ms]
#   Range (min … max):   319.2 ms … 1589.8 ms    10 runs

# Benchmark #2: dig TXT +short o-o.myaddr.l.google.com @8.8.4.4
#   Time (mean ± σ):     681.0 ms ± 389.4 ms    [User: 2.6 ms, System: 5.9 ms]
# Range (min … max):   236.3 ms … 1212.3 ms    11 runs
##
# ❯ hyperfine 'dig TXT +short o-o.myaddr.l.google.com @8.8.4.4' 'stunclient stun.stunprotocol.org'
# Benchmark #1: dig TXT +short o-o.myaddr.l.google.com @8.8.4.4
#   Time (mean ± σ):      1.209 s ±  0.785 s    [User: 2.5 ms, System: 6.8 ms]
#   Range (min … max):    0.211 s …  2.747 s    10 runs

# Benchmark #2: stunclient stun.stunprotocol.org
#   Time (mean ± σ):      1.670 s ±  0.644 s    [User: 2.0 ms, System: 3.4 ms]
# Range (min … max):    0.845 s …  2.585 s    10 runs
###
function ncp {
    cat | gnc -c localhost 2000
}
##
function router-ip {
    #: This will return the phone's IP when you are connected to its hotspot.
    ##
    if isDarwin ; then
        netstat -nr | perl -ne 'if (/^default\s+(\d+\.\d+\.\d+\.\d+)/) { print "$1\n"; exit }' | head -n1
    else
        @NA
    fi | cat-copy-if-tty
}
aliasfn ip-router router-ip

function hotspot-http-open {
    open "http://$(ip-router):8181/"
}
##
##
#: Captive-portal handling: the public Wi-Fi that hands out DHCP and DNS but
#: intercepts all HTTP until you click a button on a login page. The probing
#: lives in =golang/wifi-login-site=; these are thin wrappers around it. See
#: =golang/wifi-login-site/readme.org=.
##
typeset -g wifi_login_site_bait_url="${wifi_login_site_bait_url:-http://neverssl.com}"
#: neverssl.com exists for exactly this job: plain HTTP, no HSTS, no-store. A
#: hostname you type gets forced to HTTPS by every modern browser, which a
#: portal cannot intercept, so you get a TLS error instead of a login form.
##
function h-wifi-login-site-dep {
    #: Builds the detector on first use. It is stdlib-only and pinned below the
    #: installed Go toolchain precisely so that this build needs no network --
    #: the first run happens on a Wi-Fi that has no internet yet.
    ##
    ensure-cmd go jq @RET
    ensure-dep1 wifi-login-site go-install-local "${NIGHTDIR}/golang/wifi-login-site" @RET
}

function net-dns-network-get {
    : "prints the DNS servers this network advertised (DHCP or IPv6 RA), one per line, falling back to the router"
    #: macOS keeps them in the State store even when the Setup store pins
    #: manual servers, which is exactly the case where we need them: a captive
    #: network blocks our 8.8.8.8 until we log in, but its own resolver works.
    #: `ipconfig getoption en0 domain_name_server` is empty on this Mac, since
    #: [agfi:darwin-net-static-set] leaves it with no DHCP lease at all.
    ##
    @darwinOnly

    local global
    global="$(ec 'show State:/Network/Global/IPv4' | scutil)" @TRET

    local servers=()
    if [[ "${global}" =~ 'PrimaryService\s*:\s*(\S+)' ]] ; then
        servers=( ${(@f)"$(ec "show State:/Network/Service/${match[1]}/DNS" |
            scutil |
            perl -ne 'if (/ServerAddresses\s*:\s*<array>/) { $in = 1 ; next }
                      if ($in && /^\s*}/) { $in = 0 }
                      if ($in && /^\s*\d+\s*:\s*(\S+)/) { print "$1\n" }')"} )
    fi

    if (( ${#servers} == 0 )) ; then
        #: Gateways on captive networks nearly always forward DNS themselves.
        servers=( "$(router-ip)" ) @TRET
    fi

    print -rl -- "${servers[@]}"
}

function net-dns-alive-p {
    : "returns 0 iff the given DNS server answers a query within a second"
    local server="${1:?}"
    local name="${net_dns_alive_name:-captive.apple.com}"
    ensure-cmd dig @RET

    #: dig exits 0 on any answer, NXDOMAIN included, and 9 when nothing
    #: replied; an answered query is all "alive" means here.
    command dig +short +time=1 +tries=1 "${name}" "@${server}" &> /dev/null
}

function net-dns-network-alive-get {
    : "prints the first advertised DNS server that answers, or fails"
    local s
    for s in ${(@f)"$(net-dns-network-get)"} ; do
        if net-dns-alive-p "${s}" ; then
            ec "${s}"
            return 0
        fi
    done

    return 1
}
##
function h-wifi-login-site-raw {
    : "runs the detector, printing its JSON verdict"
    local dns_p="${wifi_login_site_dns_p:-y}"
    h-wifi-login-site-dep @RET

    local opts=()
    test -z "${wifi_login_site_timeout}" ||
        opts+=(-timeout "${wifi_login_site_timeout}")

    if bool "${dns_p}" ; then
        #: Ask the network's own resolver as well; see [agfi:net-dns-network-get].
        #: Only a live one: a dead one would cost a full timeout for nothing.
        local dns
        if dns="$(net-dns-network-alive-get 2>/dev/null)" && test -n "${dns}" ; then
            opts+=(-dns "${dns}")
        fi
    fi

    wifi-login-site detect "$opts[@]"
}

function h-wifi-login-site-detect {
    : "prints this network's verdict as tab-separated state, url, via and the system resolver's own state"
    h-wifi-login-site-raw |
        jq -r '[.state, .url // "", .via // "", .resolvers.system // ""] | @tsv'
}

function wifi-login-site-explain {
    : "shows the full per-probe detection detail, for when the verdict looks wrong"
    h-wifi-login-site-raw | jq .
}

function net-captive-portal-p {
    : "returns 0 iff HTTP on this network is being intercepted by a captive portal"
    #: Deliberately not built on [agfi:isNet], which pings 8.8.8.8. Captive
    #: networks usually drop ICMP, so gating on [agfi:assert-net] would abort
    #: the very commands you need here; and the portals that do let a ping
    #: through still hijack every HTTP request. Only an HTTP probe can answer
    #: this, which is why [agfi:isNet] is left alone rather than extended.
    ##
    local tsv
    tsv="$(h-wifi-login-site-detect)" @TRET

    local -a f
    f=("${(@ps:\t:)tsv}")
    [[ "${f[1]}" == portal ]]
}

function h-url-host-ip-p {
    : "returns 0 iff the URL's host is an IP literal, which no resolver is needed for"
    local url="${1:?}"

    [[ "${url}" =~ '^[a-zA-Z][a-zA-Z0-9+.-]*://(\d{1,3}(\.\d{1,3}){3}|\[[0-9a-fA-F:.]+\])(:\d+)?(/|\?|#|$)' ]]
}

function wifi-login-site-get {
    : "prints the URL to open to log into the current public Wi-Fi"
    #: Cascade, strongest evidence first. The reasoning behind each rung is in
    #: =golang/wifi-login-site/readme.org=.
    ##
    local dns_switch_p="${wifi_login_site_dns_switch_p:-y}"

    local tsv=''
    tsv="$(h-wifi-login-site-detect)" || tsv=''

    if test -z "${tsv}" ; then
        #: Degrade instead of failing. The detector being missing or
        #: unbuildable coincides with having no internet to build it with, and
        #: the bait URL is what an unnamed portal would have got anyway.
        ecgray "$0: detection unavailable; falling back to ${wifi_login_site_bait_url}"
        ec "${wifi_login_site_bait_url}" | cat-copy-if-tty
        return 0
    fi

    local -a f
    f=("${(@ps:\t:)tsv}")
    local state="${f[1]}" url="${f[2]}" system_dns="${f[4]}" out=''

    case "${state}" in
        portal)
            if test -n "${url}" ; then
                #: The network named its own login page; nothing beats that.
                out="${url}"
            else
                #: Hijacked in place, so any plain-HTTP page lands on the portal.
                out="${wifi_login_site_bait_url}"
            fi

            if bool "${dns_switch_p}" && [[ "${system_dns}" == blocked ]] &&
                    ! h-url-host-ip-p "${out}" ; then
                #: The portal was seen only through the network's resolver; the
                #: browser, resolving through our pinned servers, would never
                #: find that hostname. Lend it the network's DNS until the
                #: login is done. Chatter to stderr: stdout is the URL.
                wifi-login-site-dns-switch >&2 @STRUE
            fi
            ;;
        blocked|unknown)
            #: HTTP is not being intercepted at all, so a portal, if there is
            #: one, is most likely served by the gateway itself. Generalises
            #: [agfi:hotspot-http-open], which hardcodes port 8181.
            local router
            router="$(router-ip)" @TRET
            out="http://${router}"
            ;;
        online)
            if bool "${wifi_login_site_force}" ; then
                out="${wifi_login_site_bait_url}"
            else
                ecgray "$0: no captive portal detected; you are already online"
                return 1
            fi
            ;;
        *)
            ecerr "$0: unrecognized state from wifi-login-site: ${state}"
            return 1
            ;;
    esac

    ec "${out}" | cat-copy-if-tty
}

function wifi-login-site-open {
    : "opens the login page of the current public Wi-Fi in the browser"
    local url
    #: Plain @RET rather than @TRET: being already online is an ordinary
    #: outcome of this command, not an exception worth a stacktrace.
    url="$(wifi-login-site-get)" @RET

    reval-ec browser-open "${url}"
}
##
#: Lending the browser the network's DNS. The prober can see a portal through
#: the network's resolver (=-dns=), but the browser resolves through the
#: manual list pinned on the Wi-Fi service, which the portal blocks. So for the
#: duration of the login the service's manual list is cleared -- =Empty= is
#: macOS for "use what the network handed out" -- and put back afterwards.
#: Needs no sudo on this Mac. Three things put it back, all idempotent:
#:   - the WIFI_LOGIN_DNS watcher, once the verdict is online or on timeout;
#:   - the SSID hooks in =monitor/hooks.zsh=, on leaving the network;
#:   - [agfi:wifi-login-site-dns-restore], by hand.
#: The saved list lives in redis so any of the three, in any shell, can find it.
##
typeset -g WIFI_LOGIN_DNS_MARKER='WIFI_LOGIN_DNS'
redis-defvar wifi_login_site_dns_saved
redis-defvar wifi_login_site_dns_saved_service

function h-wifi-login-site-dns-current {
    : "prints the manual DNS list of the given service, space-joined, or Empty"
    local svc="${1:?}"

    local out
    out="$(@opts networks [ "${svc}" ] quiet_p y @ darwin-dns-get)" @TRET

    if [[ "${out}" == *"There aren't any DNS Servers"* ]] ; then
        ec Empty
    else
        ec "${(j: :)${(f)out}}"
    fi
}

function wifi-login-site-dns-switch {
    : "makes the default-route service use the network's own DNS until [agfi:wifi-login-site-dns-restore]"
    local timeout_s="${wifi_login_site_dns_timeout_s:-900}"
    @darwinOnly

    local svc
    svc="$(net-default-service)" @TRET
    if test -z "${svc}" ; then
        ecerr "$0: no network service carries the default route"
        return 1
    fi

    local current
    current="$(h-wifi-login-site-dns-current "${svc}")" @TRET

    if [[ "${current}" == Empty ]] && test -z "$(wifi_login_site_dns_saved_get)" ; then
        ecgray "$0: ${svc} already uses the network's DNS; nothing to switch"
        return 0
    fi

    #: setnx: if an earlier switch was never restored, the real list is the
    #: one already saved, and what we see now is just our own Empty.
    wifi_login_site_dns_saved_service_setnx "${svc}"
    wifi_login_site_dns_saved_setnx "${current}"

    @opts networks [ "${svc}" ] @ darwin-dns-set Empty @RET

    #: One watcher at a time; restarting it is how the deadline is refreshed.
    #: In the garden, so it outlives the terminal that opened the portal.
    kill-marker "${WIFI_LOGIN_DNS_MARKER}" &> /dev/null || true
    awaysh-bnamed "${WIFI_LOGIN_DNS_MARKER}" h-wifi-login-site-dns-watch "${timeout_s}"

    ecgray "$0: ${svc} now resolves through the network's DNS; restoring once online or in ${timeout_s}s"
}

function h-wifi-login-site-dns-restore-apply {
    : "puts the saved DNS list back and forgets it; does not touch the watcher"
    #: Split from [agfi:wifi-login-site-dns-restore] because the watcher calls
    #: this on itself, and killing its own marker first would leave the list
    #: un-restored.
    ##
    local saved svc
    saved="$(wifi_login_site_dns_saved_get)" @TRET
    svc="$(wifi_login_site_dns_saved_service_get)" @TRET

    if test -z "${saved}" || test -z "${svc}" ; then
        #: Nothing switched, or already restored. Silent: the SSID hooks call
        #: this on every network change.
        return 0
    fi

    @opts networks [ "${svc}" ] @ darwin-dns-set ${=saved} @RET

    wifi_login_site_dns_saved_del
    wifi_login_site_dns_saved_service_del
    ecgray "$0: ${svc} DNS restored to: ${saved}"
}

function wifi-login-site-dns-restore {
    : "undoes [agfi:wifi-login-site-dns-switch]: stops the watcher and puts the saved DNS list back"
    kill-marker "${WIFI_LOGIN_DNS_MARKER}" &> /dev/null || true
    h-wifi-login-site-dns-restore-apply
}

function h-wifi-login-site-dns-watch {
    : "the WIFI_LOGIN_DNS job: polls until the portal is solved or the deadline passes, then restores"
    local deadline_s="${1:-900}"
    local poll_s="${wifi_login_site_dns_poll_s:-5}"

    local start="${EPOCHSECONDS}" tsv state
    while (( EPOCHSECONDS - start < deadline_s )) ; do
        sleep "${poll_s}"

        tsv="$(h-wifi-login-site-detect 2> /dev/null)" || continue
        state="${${(@ps:\t:)tsv}[1]}"
        if [[ "${state}" == online ]] ; then
            break
        fi
    done

    h-wifi-login-site-dns-restore-apply
}
##
#: The same surface under the other name this thing goes by. [agfi:aliasfn]
#: defines real functions, so these complete and can be swapped like any other.
aliasfn wifi-captive-portal-open wifi-login-site-open
aliasfn wifi-captive-portal-url wifi-login-site-get
aliasfn wifi-captive-portal-explain wifi-login-site-explain
aliasfn wifi-captive-portal-p net-captive-portal-p
aliasfn wifi-captive-portal-dns-switch wifi-login-site-dns-switch
aliasfn wifi-captive-portal-dns-restore wifi-login-site-dns-restore
#: ... and the predicate under the wifi-login-site prefix, for symmetry.
aliasfn wifi-login-site-p net-captive-portal-p
##
function ip-internal-get {
    : "Use 'ipconfig getifaddr en1' for wireless, or 'ipconfig getifaddr en0' for ethernet."

    ifconfig | grep "inet "
}

function ip-internal-get1 {
    ip-internal-get | gsed 1d | rget 'inet\s+(\d+\.\d+\.\d+\.\d+)' |
        cat-copy-if-tty
}
##
##
function http-static-py {
    python3 -m http.server "${1:-8000}"
}
##
function http-static-caddy {
    caddy file-server --browse --listen "${2:-0.0.0.0}:${1:-8000}"
}
aliasfn http-static http-static-caddy
##
aliasfn wifi-info wifi network # @darwinonly
##
# aliasfn speedtest-py pipx run speedtest-cli
aliasfn speedtest-py python -m speedtest

function speedtest-i() {
    local q="$(fz-createquery "$@")"

    speedtest-py --server "$(speedtest-py --list | fzp "$q" | ghead -n 1 | cut -d ')' -f1 | trimsed)"
}
##
typeset -g maxmind_db_1="$nightNotes/private/resources/databases/ip_geolocation_maxmind/GeoLite2-City.mmdb"

function ip-geolocate-mm-country() {
    ip-geolocate-mm "$@" | jqm '.[].Records[].Record | .country.names.en'
}

function ip-geolocate-mm() {
    local ip="${1:?}"

    local db="${maxmind_db_1}"
    mmdbinspect -db "$db" "$ip"
}

function ip-geolocate-mm1() {
    # https://unix.stackexchange.com/questions/7399/ip-to-country-console-command
    # https://dev.maxmind.com/geoip/geoipupdate/

    # use `man mmdblookup` for the lookup args
    local ip="${1:?}" lookup=("${@[2,-1]}")

    local db="${maxmind_db_1}"
    revaldbg mmdblookup --file $db --ip "$ip" $lookup[@]
}

function ip-geolocate2() {
    local ip="${1:?}"

    gurl ipinfo.io/"$ip"/geo
    # ipinfo has a rate limit. ifconfig.me provides a similar service (plus a REST-like API). Also ifonfo.io has blocked Iran.
}

function ip-geolocate1() {
    local ip="${1:?}"

    geo.bash -a "$ip" -o country
}

function ip-geolocate() {
    if test -e "${maxmind_db_1}" ; then
        ip-geolocate-mm-country "$@"
    else
        ip-geolocate1 "$@"
    fi
}
##
function mycountry() {
    local ip
    ip="$(myip)" || {
        ecerr "$0: No net"
        return 1
    }
    ip-geolocate "$ip" # ~0.9s
}
# alias mycountry='geo.bash -o country' # ~2.4s
# `whois "$(myip)"` has lots of info but is even more slow
##
function isIran() {
    # @alt isIranTLS
    # https://superuser.com/questions/1629020/whats-a-quick-way-to-check-if-a-tls-handshake-is-possible-with-twitter-com

    [[ "$(mycountry)" == Iran ]]

    ## faster
    # ! ping -q -c 1 -W 1 facebook.com &>/dev/null #  faster when it succeeds
    # ! ping -q -c 1 -W 1 69.171.250.35 &>/dev/null # (facebook's ip) succeeds even in Iran
}

function isIranTLS() {
    # takes 1.3s even if it succeeds, as openssl is blocking
    ! { { gtimeout 1.3s openssl s_client -connect www.youtube.com:443 ; true }  | rg -F 'BEGIN CERTIFICATE' }
}

function isIranHTTP() {
    # this works with any blocked HTTP website
    curl -s http://whatismyip.akamai.com/ | silent rg -F 'peyvandha.ir'
}
##
function bwh {
    bella_zsh_disable1

    sudo bandwhich -p -a "$@"
}
##
function darwin-net-static-set {
    if isMBP ; then
        reval-ec networksetup -setmanual Wi-Fi 192.168.1.56 255.255.0.0 192.168.1.1

    elif isMB2 ; then
        ##
        # reval-ec networksetup -setmanual Wi-Fi 192.168.1.57 255.255.0.0 192.168.1.1
        ###
        local router_ip
        router_ip="$(ip-router)" @TRET
        our_ip="${router_ip%.*}.57"
        if [[ "${our_ip}" == "${router_ip}" ]] ; then
            our_ip="${router_ip%.*}.1"
            ecbold "$0: router_ip is already ${router_ip}, setting our_ip to ${our_ip} instead."
        fi

        ecgray "router_ip: ${router_ip}"
        ecgray "our_ip: ${our_ip}"

        reval-ec networksetup -setmanual Wi-Fi "${our_ip}" 255.255.255.0 "${router_ip}"
        ##
        # if isDeus || [[ "${router_ip}" =~ '^192\.168\.187\.' ]] ; then
        #     reval-ec networksetup -setmanual Wi-Fi 192.168.187.57 255.255.255.0 "${router_ip}"

        # else
        #     ecerr "$0: router_ip does not match expected subnet."
        #     reval-ec darwin-net-static-unset
        # fi
        ###
    else
        @NA
    fi
    ##
    # This did not work. We could not reach the internet and the LAN could not reach us.
    # networksetup -setmanualwithdhcprouter Wi-Fi 192.168.1.56
}

function darwin-net-static-unset {
    networksetup -setdhcp Wi-Fi
}
##
function net-local-wifi-enable-darwin {
    reval-ec networksetup -setnetworkserviceenabled FakeNet on
}

function net-local-wifi-disable-darwin {
    reval-ec networksetup -setnetworkserviceenabled FakeNet off
}
##
function vpn-restart {
    local timeout=10

    fz_opts=(-1) fftr trojan-client-aeirya && reval-timeout "$timeout" ci91

    # fz_opts=(-1) fftr dreamer-1035 && reval-timeout "$timeout" ci35
}
aliasfn 'zz' vpn-restart
##
function net-default-interface {
    : "outputs the interface carrying the default route, e.g. en0, en10, utun3"
    #: Used by [agfi:office-p] to tell a physical link apart from a VPN tunnel.
    ##
    local out
    out="$(command route -n get default 2>/dev/null)" || return 1

    #: Matching natively instead of via [agfi:rget] because this is called often,
    #: and rget forks and can touch the clipboard through `cat-copy-if-tty`.
    [[ "$out" =~ 'interface:[[:space:]]*([^[:space:]]+)' ]] || return 1
    ec "$match[1]"
}

function net-default-ipv4 {
    : "outputs the IPv4 address of the interface carrying the default route"
    local iface
    iface="$(net-default-interface)" || return 1

    command ipconfig getifaddr "$iface" 2>/dev/null
}

function net-default-service {
    : "outputs the networksetup service name of the interface carrying the default route, e.g. Wi-Fi"
    #: For the `networksetup -set*` family, which wants the service, not the
    #: device. [agfi:darwin-proxies-gen] walks every service; this names the
    #: one to pass when a setting must not leak into the VPN tunnels.
    ##
    @darwinOnly

    local iface
    iface="$(net-default-interface)" || return 1

    #: Two lines per service:
    #:   (4) Wi-Fi
    #:   (Hardware Port: Wi-Fi, Device: en0)
    #: A disabled service has `(*)` in place of the number.
    iface="${iface}" perl -ne '
        if (/^\((?:\*|\d+)\)\s+(.*?)\s*$/) { $svc = $1 ; next }
        if (/^\(Hardware Port:.*,\s*Device:\s*\Q$ENV{iface}\E\)/) { print "$svc\n" ; exit }
    ' <<< "$(command networksetup -listnetworkserviceorder)"
}
##
