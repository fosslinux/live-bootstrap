/*
SPDX-FileCopyrightText: 2023 Richard Masters <grick23@gmail.com>
SPDX-License-Identifier: MIT

Replace the first occurrence of a byte sequence in a file.
*/

#include <string.h>
#include <stdio.h>
#include <stdlib.h>
#include <fcntl.h>
#include <unistd.h>
#include "M2libc/bootstrappable.h"

char *read_file(char *name, int *size) {
    int fd = open(name, O_RDONLY, 0);
    require(fd >= 0, "Cannot open input\n");
    *size = lseek(fd, 0, SEEK_END);
    require(*size >= 0, "Cannot determine input size\n");
    require(lseek(fd, 0, SEEK_SET) == 0, "Cannot rewind input\n");
    char *buf = malloc(*size + 1);
    require(buf != NULL, "Cannot allocate input buffer\n");
    int offset = 0;
    while (offset < *size) {
        int n = read(fd, buf + offset, *size - offset);
        require(n > 0, "Cannot read input\n");
        offset += n;
    }
    close(fd);
    return buf;
}

void write_all(int fd, char *buf, int size) {
    while (size > 0) {
        int n = write(fd, buf, size);
        require(n > 0, "Cannot write patched file\n");
        buf += n;
        size -= n;
    }
}

int main(int argc, char **argv) {
    require(argc == 4, "Usage: simple-patch FILE BEFORE AFTER\n");
    int size;
    int old_size;
    int new_size;
    char *data = read_file(argv[1], &size);
    char *before = read_file(argv[2], &old_size);
    char *after = read_file(argv[3], &new_size);
    require(old_size > 0, "Empty search pattern\n");

    int pos = 0;
    while (pos <= size - old_size) {
        if (data[pos] == before[0]) {
            if (memcmp(data + pos, before, old_size) == 0) break;
        }
        pos += 1;
    }
    require(pos <= size - old_size, "Pattern not found\n");

    /* Only truncate after matching. Write the three spans without a second copy. */
    int fd = open(argv[1], O_WRONLY | O_TRUNC, 0);
    require(fd >= 0, "Cannot open file for patching\n");
    write_all(fd, data, pos);
    write_all(fd, after, new_size);
    pos += old_size;
    write_all(fd, data + pos, size - pos);
    require(close(fd) == 0, "Cannot close patched file\n");
    return EXIT_SUCCESS;
}
