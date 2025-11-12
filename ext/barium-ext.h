/*  This file is part of the Barium toolkit.
 *  Copyright (C) 2025 Tom Szilagyi
 *  SPDX-License-Identifier: MIT
 */

#pragma once

int barium_portable_errno ();

struct procinfo
{
   long pid; // long instead of pid_t for arch-independent struct layout
   int fd_in;
   int fd_out;
   int fd_err;
};

int shell (char** args, struct procinfo* pi);
