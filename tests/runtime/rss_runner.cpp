#include <cerrno>
#include <cstdio>
#include <cstdlib>
#include <sys/resource.h>
#include <sys/types.h>
#include <sys/wait.h>
#include <unistd.h>

int main(int argc, char** argv) {
    if (argc < 2) {
        std::fprintf(stderr, "usage: rss_runner PROGRAM [ARG ...]\n");
        return 2;
    }

    const pid_t child = fork();
    if (child < 0) {
        std::perror("fork");
        return 2;
    }
    if (child == 0) {
        execv(argv[1], argv + 1);
        std::perror("execv");
        _exit(127);
    }

    int status = 0;
    rusage usage{};
    while (wait4(child, &status, 0, &usage) < 0) {
        if (errno != EINTR) {
            std::perror("wait4");
            return 2;
        }
    }

#if defined(__APPLE__)
    const long maxRssKiB = (usage.ru_maxrss + 1023L) / 1024L;
#else
    const long maxRssKiB = usage.ru_maxrss;
#endif
    std::fprintf(stderr, "TULAM_MAX_RSS_KB=%ld\n", maxRssKiB);

    if (WIFEXITED(status)) {
        return WEXITSTATUS(status);
    }
    if (WIFSIGNALED(status)) {
        return 128 + WTERMSIG(status);
    }
    return 2;
}
