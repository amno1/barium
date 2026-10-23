/*  This file is part of the Barium toolkit.
 *  Copyright (C) 2025 Tom Szilagyi
 *  SPDX-License-Identifier: MIT
 */

#include "barium-ext.h"

#include <errno.h>
#include <fcntl.h>
#include <stdio.h>
#include <stdlib.h>
#include <unistd.h>
#include <sys/wait.h>

/* This function exists to make a platform-independent function symbol
 * to retrieve the value of errno. Since errno is likely to be defined
 * as a macro by the C standard library, binding it directly via
 * cffi:defcvar can be problematic on certain platforms.
 */
int
barium_portable_errno ()
{
   return errno;
}


#define RD_END 0
#define WR_END 1

static void
close_pipe (int fds [2])
{
   close (fds [RD_END]);
   close (fds [WR_END]);
}

static int
set_cloexec (int fd)
{
   int flags = fcntl (fd, F_GETFD);
   if (flags == -1)
      return -1;
   return fcntl (fd, F_SETFD, flags | FD_CLOEXEC);
}

static int
move_above_stdio (int* fd)
{
   int new_fd;
   if (*fd > STDERR_FILENO)
      return 0;
   new_fd = fcntl (*fd, F_DUPFD, STDERR_FILENO + 1);
   if (new_fd == -1)
      return -1;
   close (*fd);
   *fd = new_fd;
   return 0;
}

int
shell (char** args, struct procinfo* pi)
{
   pid_t pid;
   int stdin_fds [2];
   int stdout_fds [2];
   int stderr_fds [2];

   if (pipe (stdin_fds) == -1)
   {
      perror ("pipe");
      return -1;
   }
   if (pipe (stdout_fds) == -1)
   {
      perror ("pipe");
      close_pipe (stdin_fds);
      return -1;
   }
   if (pipe (stderr_fds) == -1)
   {
      perror ("pipe");
      close_pipe (stdin_fds);
      close_pipe (stdout_fds);
      return -1;
   }

   /* N.B.: If any of the standard streams of the parent is closed, pipe()
    * may have returned its fd number. Move such fds out of the way, so
    * that setting up the standard streams of the child (via dup2) does
    * not clobber them.
    */
   if (move_above_stdio (&stdin_fds [RD_END]) == -1 ||
       move_above_stdio (&stdin_fds [WR_END]) == -1 ||
       move_above_stdio (&stdout_fds [RD_END]) == -1 ||
       move_above_stdio (&stdout_fds [WR_END]) == -1 ||
       move_above_stdio (&stderr_fds [RD_END]) == -1 ||
       move_above_stdio (&stderr_fds [WR_END]) == -1)
   {
      perror ("fcntl");
      close_pipe (stdin_fds);
      close_pipe (stdout_fds);
      close_pipe (stderr_fds);
      return -1;
   }

   /* N.B.: The parent's ends of the pipes must not be inherited by
    * child processes spawned later. Otherwise, e.g., closing the stdin
    * of this child would not make it read EOF for as long as any such
    * other child process is alive.
    */
   if (set_cloexec (stdin_fds [WR_END]) == -1 ||
       set_cloexec (stdout_fds [RD_END]) == -1 ||
       set_cloexec (stderr_fds [RD_END]) == -1)
   {
      perror ("fcntl");
      close_pipe (stdin_fds);
      close_pipe (stdout_fds);
      close_pipe (stderr_fds);
      return -1;
   }

   pid = fork ();

   if (pid < 0)
   {
      perror ("fork");
      close_pipe (stdin_fds);
      close_pipe (stdout_fds);
      close_pipe (stderr_fds);
      return -1;
   }

   if (pid == 0) // child:
   {
      close (stdin_fds [WR_END]);
      dup2 (stdin_fds [RD_END], STDIN_FILENO);
      close (stdin_fds [RD_END]);

      close (stdout_fds [RD_END]);
      dup2 (stdout_fds [WR_END], STDOUT_FILENO);
      close (stdout_fds [WR_END]);

      close (stderr_fds [RD_END]);
      dup2 (stderr_fds [WR_END], STDERR_FILENO);
      close (stderr_fds [WR_END]);

      execvp (args [0], args);
      perror ("execvp");
      _exit (EXIT_FAILURE);
   }

   // parent:
   close (stdin_fds [RD_END]);
   close (stdout_fds [WR_END]);
   close (stderr_fds [WR_END]);

   pi->pid = pid;
   pi->fd_in = stdin_fds [WR_END];
   pi->fd_out = stdout_fds [RD_END];
   pi->fd_err = stderr_fds [RD_END];

   return 0;
}
