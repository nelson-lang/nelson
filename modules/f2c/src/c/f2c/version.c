#include "embedded.h"
char F2C_version[] = "20170901";
char xxxvers[] = "\n@(#) NELSON FORTRAN 77 to C Translator, VERSION 20170901\n";

#ifdef F2C_EMBEDDED
void
f2ct_register_version(void)
{
    F2C_STATE(F2C_version);
    F2C_STATE(xxxvers);
}
#endif
