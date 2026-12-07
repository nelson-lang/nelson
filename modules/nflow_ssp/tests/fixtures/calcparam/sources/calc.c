/*=============================================================================*/
/* Copyright (c) 2016-present Allan CORNET (Nelson)                            */
/*=============================================================================*/
/* This file is part of Nelson.                                                */
/*=============================================================================*/
/* LICENCE_BLOCK_BEGIN                                                         */
/* SPDX-License-Identifier: LGPL-3.0-or-later                                  */
/* LICENCE_BLOCK_END                                                           */
/*=============================================================================*/
/* Test FMU (FMI 2.0 Co-Simulation) with a calculated parameter:               */
/*   vr 0  k   parameter              (start 2)                                */
/*   vr 1  k2  calculatedParameter    k2 = 3 * k                               */
/*   vr 2  g   parameter              (start 1)                                */
/*   vr 3  y   output                 y = g                                    */
/*=============================================================================*/
#include <stdlib.h>
#include <string.h>
#include "fmi2Functions.h"
/*=============================================================================*/
typedef struct
{
    fmi2Real k;
    fmi2Real g;
    fmi2Real time;
    const fmi2CallbackFunctions* cb;
} Instance;
/*=============================================================================*/
static fmi2Real
valueOf(const Instance* c, fmi2ValueReference vr, int* ok)
{
    *ok = 1;
    switch (vr) {
    case 0:
        return c->k;
    case 1:
        return 3.0 * c->k;
    case 2:
        return c->g;
    case 3:
        return c->g;
    default:
        *ok = 0;
        return 0.0;
    }
}
/*=============================================================================*/
const char*
fmi2GetTypesPlatform(void)
{
    return fmi2TypesPlatform;
}
/*=============================================================================*/
const char*
fmi2GetVersion(void)
{
    return fmi2Version;
}
/*=============================================================================*/
fmi2Status
fmi2SetDebugLogging(fmi2Component c, fmi2Boolean loggingOn, size_t n, const fmi2String categories[])
{
    (void)c;
    (void)loggingOn;
    (void)n;
    (void)categories;
    return fmi2OK;
}
/*=============================================================================*/
fmi2Component
fmi2Instantiate(fmi2String instanceName, fmi2Type fmuType, fmi2String fmuGUID,
    fmi2String fmuResourceLocation, const fmi2CallbackFunctions* functions, fmi2Boolean visible,
    fmi2Boolean loggingOn)
{
    Instance* c;
    (void)instanceName;
    (void)fmuGUID;
    (void)fmuResourceLocation;
    (void)visible;
    (void)loggingOn;
    if (fmuType != fmi2CoSimulation) {
        return NULL;
    }
    c = (Instance*)calloc(1, sizeof(Instance));
    if (c == NULL) {
        return NULL;
    }
    c->k = 2.0;
    c->g = 1.0;
    c->cb = functions;
    return c;
}
/*=============================================================================*/
void
fmi2FreeInstance(fmi2Component c)
{
    free(c);
}
/*=============================================================================*/
fmi2Status
fmi2SetupExperiment(fmi2Component c, fmi2Boolean toleranceDefined, fmi2Real tolerance,
    fmi2Real startTime, fmi2Boolean stopTimeDefined, fmi2Real stopTime)
{
    (void)toleranceDefined;
    (void)tolerance;
    (void)stopTimeDefined;
    (void)stopTime;
    ((Instance*)c)->time = startTime;
    return fmi2OK;
}
/*=============================================================================*/
fmi2Status
fmi2EnterInitializationMode(fmi2Component c)
{
    (void)c;
    return fmi2OK;
}
/*=============================================================================*/
fmi2Status
fmi2ExitInitializationMode(fmi2Component c)
{
    (void)c;
    return fmi2OK;
}
/*=============================================================================*/
fmi2Status
fmi2Terminate(fmi2Component c)
{
    (void)c;
    return fmi2OK;
}
/*=============================================================================*/
fmi2Status
fmi2Reset(fmi2Component c)
{
    Instance* i = (Instance*)c;
    i->k = 2.0;
    i->g = 1.0;
    i->time = 0.0;
    return fmi2OK;
}
/*=============================================================================*/
fmi2Status
fmi2GetReal(fmi2Component c, const fmi2ValueReference vr[], size_t nvr, fmi2Real value[])
{
    size_t i;
    for (i = 0; i < nvr; ++i) {
        int ok;
        value[i] = valueOf((const Instance*)c, vr[i], &ok);
        if (!ok) {
            return fmi2Error;
        }
    }
    return fmi2OK;
}
/*=============================================================================*/
fmi2Status
fmi2GetInteger(fmi2Component c, const fmi2ValueReference vr[], size_t nvr, fmi2Integer value[])
{
    (void)c;
    (void)vr;
    (void)value;
    return nvr == 0 ? fmi2OK : fmi2Error;
}
/*=============================================================================*/
fmi2Status
fmi2GetBoolean(fmi2Component c, const fmi2ValueReference vr[], size_t nvr, fmi2Boolean value[])
{
    (void)c;
    (void)vr;
    (void)value;
    return nvr == 0 ? fmi2OK : fmi2Error;
}
/*=============================================================================*/
fmi2Status
fmi2GetString(fmi2Component c, const fmi2ValueReference vr[], size_t nvr, fmi2String value[])
{
    (void)c;
    (void)vr;
    (void)value;
    return nvr == 0 ? fmi2OK : fmi2Error;
}
/*=============================================================================*/
fmi2Status
fmi2SetReal(fmi2Component c, const fmi2ValueReference vr[], size_t nvr, const fmi2Real value[])
{
    Instance* inst = (Instance*)c;
    size_t i;
    for (i = 0; i < nvr; ++i) {
        if (vr[i] == 0) {
            inst->k = value[i];
        } else if (vr[i] == 2) {
            inst->g = value[i];
        } else {
            return fmi2Error;
        }
    }
    return fmi2OK;
}
/*=============================================================================*/
fmi2Status
fmi2SetInteger(
    fmi2Component c, const fmi2ValueReference vr[], size_t nvr, const fmi2Integer value[])
{
    (void)c;
    (void)vr;
    (void)value;
    return nvr == 0 ? fmi2OK : fmi2Error;
}
/*=============================================================================*/
fmi2Status
fmi2SetBoolean(
    fmi2Component c, const fmi2ValueReference vr[], size_t nvr, const fmi2Boolean value[])
{
    (void)c;
    (void)vr;
    (void)value;
    return nvr == 0 ? fmi2OK : fmi2Error;
}
/*=============================================================================*/
fmi2Status
fmi2SetString(fmi2Component c, const fmi2ValueReference vr[], size_t nvr, const fmi2String value[])
{
    (void)c;
    (void)vr;
    (void)value;
    return nvr == 0 ? fmi2OK : fmi2Error;
}
/*=============================================================================*/
fmi2Status
fmi2GetFMUstate(fmi2Component c, fmi2FMUstate* state)
{
    (void)c;
    (void)state;
    return fmi2Error;
}
/*=============================================================================*/
fmi2Status
fmi2SetFMUstate(fmi2Component c, fmi2FMUstate state)
{
    (void)c;
    (void)state;
    return fmi2Error;
}
/*=============================================================================*/
fmi2Status
fmi2FreeFMUstate(fmi2Component c, fmi2FMUstate* state)
{
    (void)c;
    (void)state;
    return fmi2Error;
}
/*=============================================================================*/
fmi2Status
fmi2SerializedFMUstateSize(fmi2Component c, fmi2FMUstate state, size_t* size)
{
    (void)c;
    (void)state;
    (void)size;
    return fmi2Error;
}
/*=============================================================================*/
fmi2Status
fmi2SerializeFMUstate(fmi2Component c, fmi2FMUstate state, fmi2Byte bytes[], size_t size)
{
    (void)c;
    (void)state;
    (void)bytes;
    (void)size;
    return fmi2Error;
}
/*=============================================================================*/
fmi2Status
fmi2DeSerializeFMUstate(fmi2Component c, const fmi2Byte bytes[], size_t size, fmi2FMUstate* state)
{
    (void)c;
    (void)bytes;
    (void)size;
    (void)state;
    return fmi2Error;
}
/*=============================================================================*/
fmi2Status
fmi2GetDirectionalDerivative(fmi2Component c, const fmi2ValueReference vUnknown[], size_t nUnknown,
    const fmi2ValueReference vKnown[], size_t nKnown, const fmi2Real dvKnown[],
    fmi2Real dvUnknown[])
{
    (void)c;
    (void)vUnknown;
    (void)nUnknown;
    (void)vKnown;
    (void)nKnown;
    (void)dvKnown;
    (void)dvUnknown;
    return fmi2Error;
}
/*=============================================================================*/
fmi2Status
fmi2SetRealInputDerivatives(fmi2Component c, const fmi2ValueReference vr[], size_t nvr,
    const fmi2Integer order[], const fmi2Real value[])
{
    (void)c;
    (void)vr;
    (void)nvr;
    (void)order;
    (void)value;
    return fmi2Error;
}
/*=============================================================================*/
fmi2Status
fmi2GetRealOutputDerivatives(fmi2Component c, const fmi2ValueReference vr[], size_t nvr,
    const fmi2Integer order[], fmi2Real value[])
{
    (void)c;
    (void)vr;
    (void)nvr;
    (void)order;
    (void)value;
    return fmi2Error;
}
/*=============================================================================*/
fmi2Status
fmi2DoStep(fmi2Component c, fmi2Real currentCommunicationPoint, fmi2Real communicationStepSize,
    fmi2Boolean noSetFMUStatePriorToCurrentPoint)
{
    (void)noSetFMUStatePriorToCurrentPoint;
    ((Instance*)c)->time = currentCommunicationPoint + communicationStepSize;
    return fmi2OK;
}
/*=============================================================================*/
fmi2Status
fmi2CancelStep(fmi2Component c)
{
    (void)c;
    return fmi2Error;
}
/*=============================================================================*/
fmi2Status
fmi2GetStatus(fmi2Component c, const fmi2StatusKind s, fmi2Status* value)
{
    (void)c;
    (void)s;
    (void)value;
    return fmi2Discard;
}
/*=============================================================================*/
fmi2Status
fmi2GetRealStatus(fmi2Component c, const fmi2StatusKind s, fmi2Real* value)
{
    (void)c;
    (void)s;
    (void)value;
    return fmi2Discard;
}
/*=============================================================================*/
fmi2Status
fmi2GetIntegerStatus(fmi2Component c, const fmi2StatusKind s, fmi2Integer* value)
{
    (void)c;
    (void)s;
    (void)value;
    return fmi2Discard;
}
/*=============================================================================*/
fmi2Status
fmi2GetBooleanStatus(fmi2Component c, const fmi2StatusKind s, fmi2Boolean* value)
{
    (void)c;
    (void)s;
    (void)value;
    return fmi2Discard;
}
/*=============================================================================*/
fmi2Status
fmi2GetStringStatus(fmi2Component c, const fmi2StatusKind s, fmi2String* value)
{
    (void)c;
    (void)s;
    (void)value;
    return fmi2Discard;
}
/*=============================================================================*/
