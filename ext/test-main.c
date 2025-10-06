#include "barium-ext.h"

#include <stdio.h>
#include <stdlib.h>
#include <unistd.h>
#include <sys/wait.h>

int
test_shell_1 ()
{
   printf ("test_shell_1\n");

   struct procinfo pi;

   char* args [] = {"/bin/ls", "-lha", NULL};
   int rc = shell (args, &pi);
   printf ("shell: rc=%d\n", rc);
   if (rc == -1)
      exit (1);

   printf ("subprocess started, pid: %ld\n", pi.pid);
   printf ("fd_in: %d  fd_out: %d fd_err: %d\n",
           pi.fd_in, pi.fd_out, pi.fd_err);

   char buf [256];
   rc = read (pi.fd_out, buf, sizeof (buf) - 1);
   if (rc == -1)
   {
      perror ("read");
      exit (1);
   }
   printf ("read: rc=%d\n", rc);
   buf [rc] = '\0';
   printf ("=== 8< ===\n%s\n=== 8< ===\n", buf);

   waitpid (pi.pid, NULL, 0);
   return 0;
}

int
test_shell_2 ()
{
   printf ("test_shell_2\n");

   struct procinfo pi;

   char* args [] = {"stockfish", NULL};
   int rc = shell (args, &pi);
   printf ("shell: rc=%d\n", rc);
   if (rc == -1)
      exit (1);

   printf ("subprocess started, pid: %ld\n", pi.pid);
   printf ("fd_in: %d  fd_out: %d fd_err: %d\n",
           pi.fd_in, pi.fd_out, pi.fd_err);

   char buf [4096];

   rc = read (pi.fd_out, buf, sizeof (buf) - 1);
   if (rc == -1)
   {
      perror ("read");
      exit (1);
   }
   printf ("read: rc=%d\n", rc);
   buf [rc] = '\0';
   printf ("=== 8< ===\n%s\n=== 8< ===\n", buf);

   write (pi.fd_in, "uci\n", 4);

   rc = read (pi.fd_out, buf, sizeof (buf) - 1);
   if (rc == -1)
   {
      perror ("read");
      exit (1);
   }
   printf ("read: rc=%d\n", rc);
   buf [rc] = '\0';
   printf ("=== 8< ===\n%s\n=== 8< ===\n", buf);

   write (pi.fd_in, "quit\n", 5);

   waitpid (pi.pid, NULL, 0);
   return 0;
}

int
main (int argc, char** argv)
{
   printf ("barium-ext test driver\n");

   //test_shell_1 ();
   test_shell_2 ();

   return 0;
}
