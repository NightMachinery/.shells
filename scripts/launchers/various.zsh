#!/usr/bin/env zsh

until silent redis-cli ping ; do ; sleep 2 ; done
##
# run=create+start+attach
# docker: run --rm to automatically delete it when it exits
# tmuxnewsh2 docker-sourcegraph docker run --name sg --publish 127.0.0.1:7080:7080 --publish 127.0.0.1:3370:3370 --rm --volume ~/.sourcegraph/config:/etc/sourcegraph --volume ~/.sourcegraph/data:/var/opt/sourcegraph sourcegraph/server:3.18.0
##

brishgarden-boot 16 /api/v1

##
# tmuxnew trojan-go trojan-go -config ~/eva_trojan_server.json
##
# sftpgo-serve-dl 'mercy in love'
#: Using SFTP is slow when accessing the server using Iran's internet. FTP and WebDAV don't seem to work with =sftpgo portable=.

tmuxnew serve-dl-webdav-rclone rclone serve webdav ~/Downloads/ --read-only --addr :8000 --user alice --pass 'mercy in love'
##
#: caddy's memory usage sucks, and oom can kill it. We might need to add `retry` to it, but I want things to break noisily for now.

#: Caddy authenticates remote callers with basic auth, then vouches for them to
#: the garden by injecting the garden's key (see `header_up` in the Caddyfile).
#: [agfi:caddy-run-garden] reads the key inside the pane, so that it shows up in
#: no argv, and creates it if the garden, which boots asynchronously above, has
#: not written it yet. [agfi:api-key-rotate] restarts this session.
# tmuxnewsh2 serve-dl caddy run --config $NIGHTDIR/launchers/Caddyfile.json
tmuxnewsh2 serve-dl caddy-run-garden run --config $NIGHTDIR/launchers/Caddyfile
# miniserve -- . #http-server
##
# tmuxnew shadowsocks-ss ss-server -c "$nightNotes/private/configs/eva/shadowsocks/ss.json" # see `man shadowsocks-libev` for config # we might also have this in systemd: `systemctl status ss8324` # needed for the old laptop
# tmuxnew wirehole "cd ~/code/wirehole && docker-compose up"
# tmuxnewsh2 v2-socks v2ray -config $NIGHTDIR/configFiles/v2ray/socks_eva.json

# tmuxnew vless xray -config ~/vless.json
tmuxnew vless-reality xray -config ~/vless_reality_server.json
tmuxnew eva-cdn-server xray run -config ~/notes/private/configs/eva/v2ray/CDN/eva_cdn_server.json

# tmuxnew gost-ssh gost -L ssh://alice:unfamed-scaum-contagiosity-bimodal-anthranoyl@:8104
# tmuxnew gost-wss gost -L 'http+wss://alice:unfamed-scaum-contagiosity-bimodal-anthranoyl@:8103'

# tmuxnew hysteria hysteria server --config ~/hysteriav2.yaml
##
# tmuxnewsh2 hi10-notify hi10-new-notify 'mahouka|Mushoku Tensei|tokyo revenger|kumo desu ga'
##
#tmuxnew splash 'docker run -it -p 8050:8050 scrapinghub/splash'
##
borgdir=~/code/betterborg/
borg_python="$(realpath2 python3)"
# tmuxnewsh2 juliaX borg_brish_count=0 python stdborg.py # for testing iterations quickly
#: Only julia logs to the alicization channel; the other bots log to the first admin they resolve.
tmuxnew julia "dash -c 'cd $(gq $borgdir) && borg_log_chat=-1001179162919 $(gq "$borg_python") $(gq $borgdir/start_server.py)'"
tmuxnew julia_papersonegai "dash -c 'cd $(gq $borgdir) && borg_session=session_papersonegai borg_plugin_path=papersonegai_plugins borg_brish_count=1 $(gq "$borg_python") $(gq $borgdir/stdborg.py)'"
tmuxnew julia_jlib "dash -c 'cd $(gq $borgdir) && borg_session=session_jlib borg_plugin_path=jlib_plugins borg_brish_count=10 $(gq "$borg_python") $(gq $borgdir/stdborg.py)'"
#: Gemini proxy disabled: eva reaches Google's Gemini and Vertex APIs directly (2026-10-12), and nothing
#: listens on 2080 since the 2026-10-05 reboot. If Google blocks eva again, re-add this to the three borg lines below:
#: GEMINI_SPECIAL_HTTP_PROXY=http://127.0.0.1:2080
tmuxnew betterborg_stt "dash -c 'cd $(gq $borgdir) && borg_session=session_stt borg_plugin_path=stt_plugins borg_brish_count=1 $(gq "$borg_python") $(gq $borgdir/stdborg.py)'"
tmuxnew betterborg_tts "dash -c 'cd $(gq $borgdir) && borg_session=session_tts borg_plugin_path=tts_plugins borg_brish_count=1 $(gq "$borg_python") $(gq $borgdir/stdborg.py)'"
tmuxnew betterborg_llm_chat "dash -c 'cd $(gq $borgdir) && borg_session=session_llm_chat borg_plugin_path=llm_chat_plugins borg_brish_count=1 $(gq "$borg_python") $(gq $borgdir/stdborg.py)'"
#: Deprecated: guest mode (@<bot> .a CMD, betterborg's docs/guest_mode.md) replaces inline.py, which no longer imports on python-telegram-bot 20.
# tmuxnew julia_inline "dash -c 'cd $(gq $borgdir) && TELEGRAM_TOKEN=$(gq $TELEGRAM_TOKEN) $(gq "$(realpath2 python3)") $(gq $borgdir/disabled/inline.py)'"
##
# @see 'lnc-epub' for non-interactive usage
#: Disabled: lightnovel-crawler 4.x removed the Telegram bot (BOT=telegram).
# tmuxnewsh2 lightnovel-crawler PUBLIC_DATA_PATH=$HOME/Downloads/tmp PUBLIC_ADDRESS=https://files.lilf.ir/tmp/  BOT=telegram TELEGRAM_TOKEN=$TELEGRAM_TOKEN_OCEAN lightnovel-crawler
##
# if test -e ~/code/kotlin/smsq/go/config.json ; then
#     tmuxnew smsq smsq ~/code/kotlin/smsq/go/config.json
# fi
##
# tmuxnewsh2 notes-hugo indir ~cod/hugo/notes-hugo hugo --bind="127.0.0.1" --baseURL="https://notes.lilf.ir" --appendPort=false --gc --port 1313 serve
##
tmuxnewsh2 deluged deluged -d --ui-interface='127.0.0.1'
tmuxnewsh2 deluge-web deluge-web -d --interface='127.0.0.1' --port='8666' --loglevel=info
##
#: The tokens are expanded inside the pane (single quotes), where ~/.zshenv has
#: loaded them, so they never appear in tmux's start command or in any argv.
tmuxnew email-aggregator-bot zsh -c 'API_TOKEN="${emailaggbot_api_token}" DATABASE_NAME=~/mail_gather_database.db exec mail-gather-bot'
##
tmuxnew feed_updater1 zsh -c 'TSEND_TOKEN="${TSEND_TOKEN}" TSEND_BACKEND="${TSEND_BACKEND}" exec "${commands[python]}" "${commands[feed_updater1.py]}"'
##
#: The html-reports pages site. Two processes, both required, neither useful alone:
#:
#:   pages-caddy        serves ~/html-reports/site on loopback 8791. A SECOND caddy,
#:                      separate from the serve-dl one above; `admin off` in both is what
#:                      lets them coexist without seeing or reloading each other.
#:   cloudflared-pages  dials OUT to Cloudflare and holds the tunnel for pages.lilf.ir
#:                      open. This host opens no inbound port and needs no firewall
#:                      change; the only route in is back down a connection it made.
#:                      Cloudflare Access decides at the edge who may read which path.
#:
#: Start order does not matter. Caddy with no site answers 404, and the tunnel retries
#: its origin until something answers.
#:
#: The site itself arrives by rsync from the laptop (`lilf-pages-push`), so a fresh
#: server serves 404 until the first push. The guard is the Caddyfile rather than the
#: site directory for exactly that reason: a server with the config but no content is
#: correctly configured and waiting, not broken.
#:
#: Bootstrapping this from nothing: [[nightNotesPrivate:configs/eva/pages/bootstrap.org]]
if test -e "${HOME}/html-reports/Caddyfile" ; then
    #: An absolute --config. The instance this replaced was started by hand with a
    #: RELATIVE `--config Caddyfile`, which works only from one directory and is precisely
    #: what a reboot forgets -- it had been running unsupervised, reparented to init, and
    #: would not have come back.
    tmuxnewsh2 pages-caddy caddy run --config "${HOME}/html-reports/Caddyfile" --adapter caddyfile
    lilf-pages-tunnel-start
fi
##
#: open-webui (llm.lilf.ir), reachable only through its own Cloudflare tunnel, behind a
#: Cloudflare Access application that admits the owner alone. The container publishes
#: on 127.0.0.1:3000 only, and the serve-dl Caddy no longer serves the name, so this
#: tunnel is the one way in. A tunnel of its own, not the pages one, because the
#: html-reports tooling generates and reinstalls that tunnel's config.
#:
#: The config (~/.cloudflared/llm.yml) and its credentials (<tunnel id>.json, mode 600)
#: live on the host, not here. `retry` restarts the tunnel 5 s after any crash, as for
#: cloudflared-pages; metrics: curl -s http://127.0.0.1:20251/metrics
if test -e "${HOME}/.cloudflared/llm.yml" ; then
    tmuxnewsh2 cloudflared-llm retry_sleep=5 retry "${commands[cloudflared]:-${HOME}/bin/cloudflared}" tunnel --config "${HOME}/.cloudflared/llm.yml" run
fi
##
# launch-musicf.zsh
##
chronic-all
