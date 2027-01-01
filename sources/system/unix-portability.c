#ifdef __APPLE__
#define _DARWIN_C_SOURCE
#endif

#if defined(OPEN_DYLAN_PLATFORM_LINUX)
#define _GNU_SOURCE
#endif

#include <time.h>
#include <unistd.h>
#include <fcntl.h>
#include <signal.h>
#include <errno.h>
#include <dlfcn.h>
#include <dirent.h>
#include <sys/stat.h>
#include <stdio.h>
#include <stdlib.h>
#include <pwd.h>
#include <grp.h>
#include <string.h>
#ifdef __APPLE__
#include <spawn.h>
#endif


#ifdef __APPLE__
#include <crt_externs.h>
#define environ (*_NSGetEnviron())
#else
extern char **environ;
#endif

char **system_environ(void)
{
  return environ;
}

char *system_getenv(char *name)
{
  return getenv(name);
}

int system_setenv(char *name, char *value, int overwrite)
{
  return setenv(name, value, overwrite);
}

int system_unsetenv(const char *name)
{
  return unsetenv(name);
}

int system_clock_realtime(struct timespec *tp)
{
  return clock_gettime(CLOCK_REALTIME, tp);
}

/* Adapted from the SBCL run-time system, which in turn is derived
 * from the CMU CL system, which was written at Carnegie Mellon
 * University and released into the public domain.
 */
int system_spawn(char *program, char **argv, char **envp, char *dir,
                 int inherit_console,
                 int stdin_fd, int stdout_fd, int stderr_fd)
{
  int pid;
  sigset_t sset;

  /* We must close all the file descriptors except the std... ones.

     Traditionally this was done with a for loop, but this can be *very* slow
     on modern platforms where there could, potentially, be millions of possible
     descriptors.

     Most platforms now have `closefrom` available, which closes them all in
     one call. macOS doesn't have `closefrom`, so there we use `posix_spawn`
     options to do it. (Unfortunately, macOS's posix_spawn options are
     macOS-only so switching to it on all platforms also isn't an option :-/) */

#ifdef __APPLE__
  /* Set up posix_spawn *before* forking, so that we don't have to allocate
     between fork and exec. */
  posix_spawnattr_t attributes;
  posix_spawn_file_actions_t actions;

  if (posix_spawnattr_init(&attributes) != 0)
    return -1;
  if (posix_spawn_file_actions_init(&actions) != 0) {
    posix_spawnattr_destroy(&attributes);
    return -1;
  }

  /* POSIX_SPAWN_SETEXEC makes posix_spawn exec, rather than start a process.
     POSIX_SPAWN_CLOEXEC_DEFAULT makes it close open files on exec.
     Both are Apple-only options. */
  posix_spawnattr_setflags(&attributes,
                           POSIX_SPAWN_SETEXEC | POSIX_SPAWN_CLOEXEC_DEFAULT);

  /* Keep stdin, stdout and stderr, iff they're open. */
  int given[3] = { stdin_fd, stdout_fd, stderr_fd };
  for (int fd = 0; fd <= 2; fd++) {
    if (given[fd] >= 0 || fcntl(fd, F_GETFD) != -1)
      posix_spawn_file_actions_addinherit_np(&actions, fd);
  }
#endif

  pid = vfork();
  if (pid != 0) {
#ifdef __APPLE__
    posix_spawn_file_actions_destroy(&actions);
    posix_spawnattr_destroy(&attributes);
#endif
    return pid;
  }

  if (dir) {
    /* Set a new working directory */
    if (chdir(dir) != 0)
      _exit(127);
  }

  if (!inherit_console) {
    /* Put us in our own process group. */
    setsid();
  }

  /* unblock signals */
  sigemptyset(&sset);
  sigprocmask(SIG_SETMASK, &sset, NULL);

  /* Set up stdin, stdout, and stderr */
  if (stdin_fd >= 0)
    dup2(stdin_fd, 0);
  if (stdout_fd >= 0)
    dup2(stdout_fd, 1);
  if (stderr_fd >= 0)
    dup2(stderr_fd, 2);

#ifdef __APPLE__
  /* Exec the program and close all other fds in one step (see above). */
  posix_spawn(NULL, program, &actions, &attributes, argv, envp);
#else
  /* Close all other fds. */
  closefrom(3);

  /* Exec the program. */
  execve(program, argv, envp);
#endif

  /* The exec didn't work, flame out. */
  _exit(127);
}

void *system_dlopen(const char *name)
{
  return dlopen(name, RTLD_NOW | RTLD_GLOBAL);
}

DIR *system_opendir(const char *dirname)
{
  return opendir(dirname);
}

int system_closedir(DIR *dirp)
{
  return closedir(dirp);
}

struct dirent *system_readdir(DIR *dirp)
{
  return readdir(dirp);
}

const char *system_dirent_name(struct dirent *dirent)
{
  return dirent->d_name;
}

int system_open(const char *path, int oflag, mode_t mode)
{
  return (oflag & O_CREAT) ? open(path, oflag, mode) : open(path, oflag);
}

int system_stat(const char* path, struct stat* buf)
{
  return stat(path, buf);
}

int system_lstat(const char* path, struct stat* buf)
{
  return lstat(path, buf);
}

const char* unix_tmpdir(void)
{
  const char* tmpdir = getenv("TMPDIR");
  if (tmpdir == NULL || *tmpdir == '\0') {
#ifdef P_tmpdir
    tmpdir = P_tmpdir;
#else
    tmpdir = "/tmp";
#endif
  }
  return tmpdir;
}

int system_concurrent_thread_count(void)
{
  long count = sysconf(_SC_NPROCESSORS_ONLN);
  if (count < 0) {
    return 0;
  }
  return (int) count;
}

/*
  Copy from 'in_fd' file (with 'in_size' bytes) to 'out_fd'.
  Return 0 on success and -1 if there is an error.
*/
int system_copy_file_range(int in_fd, int out_fd, off_t in_size);

#ifdef __APPLE__
#include <copyfile.h>

int system_copy_file_range(int in_fd, int out_fd, off_t in_size)
{
  return fcopyfile(in_fd, out_fd, NULL, COPYFILE_ALL);
}

#endif

// FreeBSD needs <sys/types.h> for 'copy_file_range'
#if defined(OPEN_DYLAN_PLATFORM_FREEBSD)
#include <sys/types.h>
#endif

#if defined(OPEN_DYLAN_PLATFORM_LINUX) || defined(OPEN_DYLAN_PLATFORM_FREEBSD)

int system_copy_file_range(int in_fd, int out_fd, off_t in_size)
{
  // flags: used for future expansion, currently must be 0
  unsigned int flags = 0;

  // bytes copied
  ssize_t copied = 0;
  do {
    copied = copy_file_range(in_fd, NULL, out_fd, NULL, in_size, flags);
    if (copied == -1) return -1;
    in_size -= copied;
  } while (in_size > 0 && copied > 0);

  return 0;
}

#endif

// Store the homedir associated with `username` into `homedir`. `homedir_size` is the
// size of the `homedir` buffer. Returns 0 on success, -1 on failure.
int system_user_homedir (const char* username, char* homedir, int homedir_size) {
  long passwd_bufsize = 0;
  if ((passwd_bufsize = sysconf(_SC_GETPW_R_SIZE_MAX)) == -1) {
    // No hard limit, so pick a size
    passwd_bufsize = 2048;
  }
  char buffer[passwd_bufsize];
  struct passwd pwd;
  struct passwd *result = NULL;
  if (getpwnam_r(username, &pwd, buffer, passwd_bufsize, &result) != 0 || !result) {
    return -1;
  }
  int len = strlen(pwd.pw_dir);
  if (len >= homedir_size) {
    return -1;
  }
  strncpy(homedir, pwd.pw_dir, len);
  return 0;
}

// Store the username associated with `uid` into `username`. `username_size` is the size
// of the `username` buffer.  Returns 0 on success, -1 on failure.
int system_passwd_username_from_uid (uid_t uid, char* username, int username_size) {
  long passwd_bufsize = 0;
  if ((passwd_bufsize = sysconf(_SC_GETPW_R_SIZE_MAX)) == -1) {
    // No hard limit, so pick a size
    passwd_bufsize = 2048;
  }
  char buffer[passwd_bufsize];
  struct passwd pwd;
  struct passwd *result = NULL;
  if (getpwuid_r(uid, &pwd, buffer, passwd_bufsize, &result) != 0 || !result) {
    return -1;
  }
  int len = strlen(pwd.pw_name);
  if (len >= username_size) {
    return -1;
  }
  strncpy(username, pwd.pw_name, len);
  return 0;
}

int system_group_name_from_gid (gid_t gid, char *name, int name_size) {
  long group_bufsize = 0;
  if ((group_bufsize = sysconf(_SC_GETGR_R_SIZE_MAX)) == -1) {
    // No hard limit, so pick a size
    group_bufsize = 2048;
  }
  char buffer[group_bufsize];
  struct group group;
  struct group *result = NULL;
  if (getgrgid_r(gid, &group, buffer, group_bufsize, &result) < 0 || result == NULL) {
    return -1;
  }
  size_t len = strlen(group.gr_name);
  if (len >= name_size) {
    return -1;
  }
  strcpy(name, group.gr_name);
  return 0;
}
