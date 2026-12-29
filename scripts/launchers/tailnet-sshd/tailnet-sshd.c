// Starts Apple's sshd as a child and waits for it.
//
// macOS never shows its "would like to access your Documents folder" window
// for a program of its own: for /usr/sbin/sshd started by launchd it just
// refuses. A child counts as part of the program that started it, so with this
// in between, macOS asks about "tailnet-sshd" instead, one folder at a time.
//
// It takes no arguments, so that nothing else can be run through it.
#include <errno.h>
#include <pwd.h>
#include <signal.h>
#include <spawn.h>
#include <stdio.h>
#include <sys/wait.h>
#include <unistd.h>

extern char **environ;
static volatile pid_t child;

static void forward(int sig) {
    if (child > 0) kill(child, sig);
}

int main(int argc, char **argv) {
    (void)argv;
    if (argc != 1) {
        fputs("tailnet-sshd takes no arguments\n", stderr);
        return 2;
    }
    struct passwd *pw = getpwuid(getuid());
    if (!pw || getuid() == 0) return 1;
    char conf[1024], log[1024];
    if (snprintf(conf, sizeof conf, "%s/.config/tailnet-sshd/sshd_config", pw->pw_dir) >= (int)sizeof conf ||
        snprintf(log, sizeof log, "%s/Library/Logs/tailnet-sshd.log", pw->pw_dir) >= (int)sizeof log)
        return 1;

    char *args[] = {"/usr/sbin/sshd", "-D", "-f", conf, "-E", log, NULL};
    pid_t pid;
    int err = posix_spawn(&pid, args[0], NULL, NULL, args, environ);
    if (err) {
        errno = err;
        perror("sshd");
        return 1;
    }
    child = pid;
    signal(SIGTERM, forward);
    signal(SIGINT, forward);
    signal(SIGHUP, forward);

    int status;
    while (waitpid(pid, &status, 0) < 0)
        if (errno != EINTR) return 1;
    return WIFEXITED(status) ? WEXITSTATUS(status) : 1;
}
