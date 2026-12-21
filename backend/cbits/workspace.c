#include <dirent.h>
#include <errno.h>
#include <fcntl.h>
#include <stddef.h>
#include <stdlib.h>
#include <string.h>
#include <sys/stat.h>
#include <sys/types.h>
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

typedef void (*home_agents_chown_hook_fn)(const char *name);

static int chown_tree_fd(int dirfd, uid_t uid, gid_t gid, home_agents_chown_hook_fn hook) {
  int dupfd = dup(dirfd);
  if (dupfd < 0) {
    return -1;
  }
  DIR *dir = fdopendir(dupfd);
  if (dir == NULL) {
    int saved = errno;
    close(dupfd);
    errno = saved;
    return -1;
  }

  int rc = 0;
  for (;;) {
    errno = 0;
    struct dirent *entry = readdir(dir);
    if (entry == NULL) {
      if (errno != 0) {
        rc = -1;
      }
      break;
    }
    const char *name = entry->d_name;
    if (strcmp(name, ".") == 0 || strcmp(name, "..") == 0) {
      continue;
    }
    struct stat st;
    if (fstatat(dirfd, name, &st, AT_SYMLINK_NOFOLLOW) < 0) {
      if (errno == ENOENT) {
        continue;
      }
      rc = -1;
      break;
    }
    if (S_ISDIR(st.st_mode)) {
      if (hook != NULL) {
        hook(name);
      }
      int child = openat(dirfd, name, O_RDONLY | O_DIRECTORY | O_NOFOLLOW | O_CLOEXEC);
      if (child < 0) {
        if (errno == ENOENT) {
          continue;
        }
        rc = -1;
        break;
      }
      if (chown_tree_fd(child, uid, gid, hook) < 0 || fchown(child, uid, gid) < 0) {
        int saved = errno;
        close(child);
        errno = saved;
        rc = -1;
        break;
      }
      close(child);
    } else if (fchownat(dirfd, name, uid, gid, AT_SYMLINK_NOFOLLOW) < 0) {
      if (errno == ENOENT) {
        continue;
      }
      rc = -1;
      break;
    }
  }

  int saved = errno;
  closedir(dir);
  if (rc < 0) {
    errno = saved;
  }
  return rc;
}

int home_agents_chown_tree_fd_hook(int fd, uid_t uid, gid_t gid, home_agents_chown_hook_fn hook) {
  if (chown_tree_fd(fd, uid, gid, hook) < 0) {
    return -1;
  }
  return fchown(fd, uid, gid);
}

int home_agents_chown_tree_fd(int fd, uid_t uid, gid_t gid) {
  return home_agents_chown_tree_fd_hook(fd, uid, gid, NULL);
}
