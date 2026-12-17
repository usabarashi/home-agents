#include <dirent.h>
#include <errno.h>
#include <stddef.h>
#include <stdlib.h>
#include <string.h>
#include <unistd.h>

/*
 * Returns a malloc'd buffer of NUL-separated directory-entry names and stores
 * its byte length. The caller owns the buffer. fdopendir/closedir close the
 * duplicated descriptor.
 */
char *home_agents_list_dir(int fd, size_t *out_len, size_t max_entries, int *overflow) {
  if (overflow != NULL) {
    *overflow = 0;
  }
  DIR *dir = fdopendir(fd);
  if (dir == NULL) {
    close(fd);
    return NULL;
  }

  size_t capacity = 4096;
  size_t length = 0;
  char *buffer = malloc(capacity);
  if (buffer == NULL) {
    closedir(dir);
    return NULL;
  }

  struct dirent *entry;
  size_t count = 0;
  for (;;) {
    errno = 0;
    entry = readdir(dir);
    if (entry == NULL) {
      if (errno != 0) {
        free(buffer);
        closedir(dir);
        return NULL;
      }
      break;
    }
    const char *name = entry->d_name;
    if (strcmp(name, ".") == 0 || strcmp(name, "..") == 0) {
      continue;
    }
    if (count >= max_entries) {
      if (overflow != NULL) {
        *overflow = 1;
      }
      break;
    }
    count++;
    size_t name_length = strlen(name);
    if (length + name_length + 1 > capacity) {
      while (length + name_length + 1 > capacity) {
        capacity *= 2;
      }
      char *grown = realloc(buffer, capacity);
      if (grown == NULL) {
        free(buffer);
        closedir(dir);
        return NULL;
      }
      buffer = grown;
    }
    memcpy(buffer + length, name, name_length);
    length += name_length;
    buffer[length++] = '\0';
  }

  closedir(dir);
  if (out_len != NULL) {
    *out_len = length;
  }
  return buffer;
}

void home_agents_free(void *pointer) {
  free(pointer);
}
