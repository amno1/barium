/*  This file is part of the Barium toolkit.
 *  Copyright (C) 2025 Tom Szilagyi
 *  SPDX-License-Identifier: MIT
 */

#include "barium-ext.h"

#include <errno.h>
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
      return -1;
   }
   if (pipe (stderr_fds) == -1)
   {
      perror ("pipe");
      return -1;
   }

   pid = fork ();

   if (pid < 0)
   {
      perror ("fork");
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
      exit (EXIT_FAILURE);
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
