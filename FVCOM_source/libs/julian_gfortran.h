/* fortran.h has an include guard. Keep its name mangling and change
 * only the encoding of .TRUE. for the GNU Fortran caller. */
#include "fortran.h"
#undef FTRUE
#define FTRUE ((RL_INT4) 1)
