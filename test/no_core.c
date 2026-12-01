




#include <sys/prctl.h>

__attribute__((constructor)) static void no_core(void) {
    prctl(PR_SET_DUMPABLE, 0, 0, 0, 0);
}
