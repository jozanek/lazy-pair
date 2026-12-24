#include <fcntl.h>
#include <unistd.h>

/* Returns when the data of this file is on the disk, so that a power loss does not lose it.
   On macOS, fsync only gives the data to the drive, and the drive can still keep it in its own memory. */
int lazy_pair_sync(int fd) {
#ifdef F_FULLFSYNC
  /* Some file systems do not know this call, for example network drives. */
  if (fcntl(fd, F_FULLFSYNC) != -1) return 0;
#endif
  return fsync(fd);
}
