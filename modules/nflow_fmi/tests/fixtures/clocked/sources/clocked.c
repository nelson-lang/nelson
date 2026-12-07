/*=============================================================================*/
/* Copyright (c) 2016-present Allan CORNET (Nelson)                            */
/*=============================================================================*/
/* This file is part of Nelson.                                                */
/*=============================================================================*/
/* LICENCE_BLOCK_BEGIN                                                         */
/* SPDX-License-Identifier: LGPL-3.0-or-later                                  */
/* LICENCE_BLOCK_END                                                           */
/*=============================================================================*/
/* Test FMU (FMI 3.0 Co-Simulation with Event Mode, Model Exchange and         */
/* Scheduled Execution):                                                       */
/*   vr 1  tick       input clock, constant interval 0.2 s                     */
/*   vr 2  trig       input clock, triggered                                   */
/*   vr 3  every2     output clock, ticks on every second tick                 */
/*   vr 4  u          Float64 input clocked by tick                            */
/*   vr 5  acc        Float64 output clocked by tick: sum of u at the ticks    */
/*   vr 6  count      Int32 output clocked by tick: number of ticks            */
/*   vr 7  trigCount  Int32 output clocked by trig: number of trig ticks       */
/*   vr 8  y          Float64 output: the time (a continuous state, dy/dt = 1, */
/*                    in Model Exchange)                                       */
/*   vr 9  binIn      Binary input                                             */
/*   vr 10 binOut     Binary output: every byte of binIn plus one              */
/*   vr 11 tag        String input clocked by tick                             */
/*   vr 12 label      String output clocked by tick: "<tag>:<count>"           */
/*   vr 13 der(y)     derivative of y (Model Exchange)                         */
/* The clocked variables are only reachable in Event Mode (or in a partition   */
/* of Scheduled Execution): any other access is an error.                      */
/* Built with CLOCKED_NO_STATE, the Model Exchange interface has no continuous */
/* state: y is then the time set by the importer.                              */
/*=============================================================================*/
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include "fmi3Functions.h"
/*=============================================================================*/
#ifdef CLOCKED_NO_STATE
#define CLOCKED_NX 0
#else
#define CLOCKED_NX 1
#endif
#define BIN_MAX 64
#define TEXT_MAX 64
typedef struct
{
    double time;
    int scheduled;
    double u;
    double acc;
    int count;
    int trigCount;
    double y;
    unsigned char binIn[BIN_MAX];
    size_t binInSize;
    unsigned char binOut[BIN_MAX];
    size_t binOutSize;
    int every2;
    int inEvent;
    char tag[TEXT_MAX];
    char label[2 * TEXT_MAX];
    fmi3InstanceEnvironment env;
    fmi3ClockUpdateCallback clockUpdate;
} Instance;
/*=============================================================================*/
static void
updateBinary(Instance* c)
{
    size_t i;
    c->binOutSize = c->binInSize;
    for (i = 0; i < c->binInSize; i++) {
        c->binOut[i] = (unsigned char)(c->binIn[i] + 1);
    }
}
/*=============================================================================*/
static void
resetInstance(Instance* c)
{
    c->time = 0.0;
    c->u = 0.0;
    c->acc = 0.0;
    c->count = 0;
    c->trigCount = 0;
    c->y = 0.0;
    c->binIn[0] = 0;
    c->binInSize = 1;
    c->every2 = 0;
    c->inEvent = 0;
    c->tag[0] = '\0';
    c->label[0] = '\0';
    updateBinary(c);
}
/*=============================================================================*/
static int
isClocked(fmi3ValueReference vr)
{
    return vr == 4 || vr == 5 || vr == 6 || vr == 7 || vr == 11 || vr == 12;
}
/*=============================================================================*/
/* A clocked variable is reachable in Event Mode, or in Scheduled Execution.   */
static int
clockedAccess(const Instance* c, fmi3ValueReference vr)
{
    return !isClocked(vr) || c->scheduled || c->inEvent;
}
/*=============================================================================*/
static void
tickPartition(Instance* c)
{
    c->count++;
    c->acc += c->u;
    snprintf(c->label, sizeof(c->label), "%s:%d", c->tag, c->count);
    if (c->count % 2 == 0) {
        c->every2 = 1;
        if (c->scheduled && c->clockUpdate) {
            c->clockUpdate(c->env);
        }
    }
}
/*=============================================================================*/
static fmi3Status
runPartition(Instance* c, fmi3ValueReference vr)
{
    if (vr == 1) {
        tickPartition(c);
        return fmi3OK;
    }
    if (vr == 2) {
        c->trigCount++;
        return fmi3OK;
    }
    return fmi3Error;
}
/*=============================================================================*/
static Instance*
createInstance(fmi3InstanceEnvironment env, int scheduled, fmi3ClockUpdateCallback clockUpdate)
{
    Instance* c = (Instance*)calloc(1, sizeof(Instance));
    if (c) {
        c->scheduled = scheduled;
        c->env = env;
        c->clockUpdate = clockUpdate;
        resetInstance(c);
    }
    return c;
}
/*=============================================================================*/
const char*
fmi3GetVersion(void)
{
    return fmi3Version;
}
/*=============================================================================*/
fmi3Status
fmi3SetDebugLogging(
    fmi3Instance instance, fmi3Boolean loggingOn, size_t nCategories, const fmi3String categories[])
{
    (void)instance;
    (void)loggingOn;
    (void)nCategories;
    (void)categories;
    return fmi3OK;
}
/*=============================================================================*/
fmi3Instance
fmi3InstantiateModelExchange(fmi3String instanceName, fmi3String instantiationToken,
    fmi3String resourcePath, fmi3Boolean visible, fmi3Boolean loggingOn,
    fmi3InstanceEnvironment instanceEnvironment, fmi3LogMessageCallback logMessage)
{
    (void)instanceName;
    (void)instantiationToken;
    (void)resourcePath;
    (void)visible;
    (void)loggingOn;
    (void)logMessage;
    return createInstance(instanceEnvironment, 0, NULL);
}
/*=============================================================================*/
fmi3Instance
fmi3InstantiateCoSimulation(fmi3String instanceName, fmi3String instantiationToken,
    fmi3String resourcePath, fmi3Boolean visible, fmi3Boolean loggingOn, fmi3Boolean eventModeUsed,
    fmi3Boolean earlyReturnAllowed, const fmi3ValueReference requiredIntermediateVariables[],
    size_t nRequiredIntermediateVariables, fmi3InstanceEnvironment instanceEnvironment,
    fmi3LogMessageCallback logMessage, fmi3IntermediateUpdateCallback intermediateUpdate)
{
    (void)instanceName;
    (void)instantiationToken;
    (void)resourcePath;
    (void)visible;
    (void)loggingOn;
    (void)earlyReturnAllowed;
    (void)requiredIntermediateVariables;
    (void)nRequiredIntermediateVariables;
    (void)logMessage;
    (void)intermediateUpdate;
    /* The clocks are only reachable in Event Mode. */
    if (!eventModeUsed) {
        return NULL;
    }
    return createInstance(instanceEnvironment, 0, NULL);
}
/*=============================================================================*/
fmi3Instance
fmi3InstantiateScheduledExecution(fmi3String instanceName, fmi3String instantiationToken,
    fmi3String resourcePath, fmi3Boolean visible, fmi3Boolean loggingOn,
    fmi3InstanceEnvironment instanceEnvironment, fmi3LogMessageCallback logMessage,
    fmi3ClockUpdateCallback clockUpdate, fmi3LockPreemptionCallback lockPreemption,
    fmi3UnlockPreemptionCallback unlockPreemption)
{
    (void)instanceName;
    (void)instantiationToken;
    (void)resourcePath;
    (void)visible;
    (void)loggingOn;
    (void)logMessage;
    (void)lockPreemption;
    (void)unlockPreemption;
    return createInstance(instanceEnvironment, 1, clockUpdate);
}
/*=============================================================================*/
void
fmi3FreeInstance(fmi3Instance instance)
{
    free(instance);
}
/*=============================================================================*/
fmi3Status
fmi3EnterInitializationMode(fmi3Instance instance, fmi3Boolean toleranceDefined,
    fmi3Float64 tolerance, fmi3Float64 startTime, fmi3Boolean stopTimeDefined, fmi3Float64 stopTime)
{
    Instance* c = (Instance*)instance;
    (void)toleranceDefined;
    (void)tolerance;
    (void)stopTimeDefined;
    (void)stopTime;
    if (!c) {
        return fmi3Error;
    }
    c->time = startTime;
    c->y = startTime;
    return fmi3OK;
}
/*=============================================================================*/
/* Co-Simulation with Event Mode and Model Exchange leave Initialization Mode */
/* for Event Mode.                                                             */
static fmi3Status
setEventMode(fmi3Instance instance, int inEvent)
{
    Instance* c = (Instance*)instance;
    if (!c) {
        return fmi3Error;
    }
    c->inEvent = inEvent;
    return fmi3OK;
}
/*=============================================================================*/
fmi3Status
fmi3ExitInitializationMode(fmi3Instance instance)
{
    return setEventMode(instance, 1);
}
/*=============================================================================*/
fmi3Status
fmi3EnterEventMode(fmi3Instance instance)
{
    return setEventMode(instance, 1);
}
/*=============================================================================*/
fmi3Status
fmi3EnterStepMode(fmi3Instance instance)
{
    return setEventMode(instance, 0);
}
/*=============================================================================*/
fmi3Status
fmi3EnterContinuousTimeMode(fmi3Instance instance)
{
    return setEventMode(instance, 0);
}
/*=============================================================================*/
fmi3Status
fmi3Terminate(fmi3Instance instance)
{
    return instance ? fmi3OK : fmi3Error;
}
/*=============================================================================*/
fmi3Status
fmi3Reset(fmi3Instance instance)
{
    Instance* c = (Instance*)instance;
    if (!c) {
        return fmi3Error;
    }
    resetInstance(c);
    return fmi3OK;
}
/*=============================================================================*/
fmi3Status
fmi3DoStep(fmi3Instance instance, fmi3Float64 currentCommunicationPoint,
    fmi3Float64 communicationStepSize, fmi3Boolean noSetFMUStatePriorToCurrentPoint,
    fmi3Boolean* eventHandlingNeeded, fmi3Boolean* terminateSimulation, fmi3Boolean* earlyReturn,
    fmi3Float64* lastSuccessfulTime)
{
    Instance* c = (Instance*)instance;
    (void)noSetFMUStatePriorToCurrentPoint;
    if (!c) {
        return fmi3Error;
    }
    c->time = currentCommunicationPoint + communicationStepSize;
    c->y = c->time;
    *eventHandlingNeeded = fmi3False;
    *terminateSimulation = fmi3False;
    *earlyReturn = fmi3False;
    *lastSuccessfulTime = c->time;
    return fmi3OK;
}
/*=============================================================================*/
fmi3Status
fmi3ActivateModelPartition(
    fmi3Instance instance, fmi3ValueReference clockReference, fmi3Float64 activationTime)
{
    Instance* c = (Instance*)instance;
    if (!c) {
        return fmi3Error;
    }
    c->time = activationTime;
    c->y = activationTime;
    return runPartition(c, clockReference);
}
/*=============================================================================*/
fmi3Status
fmi3SetClock(fmi3Instance instance, const fmi3ValueReference valueReferences[],
    size_t nValueReferences, const fmi3Clock values[])
{
    Instance* c = (Instance*)instance;
    size_t i;
    if (!c) {
        return fmi3Error;
    }
    for (i = 0; i < nValueReferences; i++) {
        if (values[i] && runPartition(c, valueReferences[i]) != fmi3OK) {
            return fmi3Error;
        }
    }
    return fmi3OK;
}
/*=============================================================================*/
fmi3Status
fmi3GetClock(fmi3Instance instance, const fmi3ValueReference valueReferences[],
    size_t nValueReferences, fmi3Clock values[])
{
    Instance* c = (Instance*)instance;
    size_t i;
    if (!c) {
        return fmi3Error;
    }
    for (i = 0; i < nValueReferences; i++) {
        if (valueReferences[i] != 3) {
            return fmi3Error;
        }
        values[i] = c->every2 ? fmi3ClockActive : fmi3ClockInactive;
        if (c->scheduled) {
            c->every2 = 0;
        }
    }
    return fmi3OK;
}
/*=============================================================================*/
fmi3Status
fmi3UpdateDiscreteStates(fmi3Instance instance, fmi3Boolean* discreteStatesNeedUpdate,
    fmi3Boolean* terminateSimulation, fmi3Boolean* nominalsOfContinuousStatesChanged,
    fmi3Boolean* valuesOfContinuousStatesChanged, fmi3Boolean* nextEventTimeDefined,
    fmi3Float64* nextEventTime)
{
    Instance* c = (Instance*)instance;
    if (!c) {
        return fmi3Error;
    }
    c->every2 = 0;
    *discreteStatesNeedUpdate = fmi3False;
    *terminateSimulation = fmi3False;
    *nominalsOfContinuousStatesChanged = fmi3False;
    *valuesOfContinuousStatesChanged = fmi3False;
    *nextEventTimeDefined = fmi3False;
    *nextEventTime = 0.0;
    return fmi3OK;
}
/*=============================================================================*/
fmi3Status
fmi3GetFloat64(fmi3Instance instance, const fmi3ValueReference valueReferences[],
    size_t nValueReferences, fmi3Float64 values[], size_t nValues)
{
    Instance* c = (Instance*)instance;
    size_t i;
    (void)nValues;
    if (!c) {
        return fmi3Error;
    }
    for (i = 0; i < nValueReferences; i++) {
        if (!clockedAccess(c, valueReferences[i])) {
            return fmi3Error;
        }
        switch (valueReferences[i]) {
        case 0:
            values[i] = c->time;
            break;
        case 13:
            values[i] = 1.0;
            break;
        case 4:
            values[i] = c->u;
            break;
        case 5:
            values[i] = c->acc;
            break;
        case 8:
            values[i] = c->y;
            break;
        default:
            return fmi3Error;
        }
    }
    return fmi3OK;
}
/*=============================================================================*/
fmi3Status
fmi3SetFloat64(fmi3Instance instance, const fmi3ValueReference valueReferences[],
    size_t nValueReferences, const fmi3Float64 values[], size_t nValues)
{
    Instance* c = (Instance*)instance;
    size_t i;
    (void)nValues;
    if (!c) {
        return fmi3Error;
    }
    for (i = 0; i < nValueReferences; i++) {
        if (valueReferences[i] != 4 || !clockedAccess(c, valueReferences[i])) {
            return fmi3Error;
        }
        c->u = values[i];
    }
    return fmi3OK;
}
/*=============================================================================*/
fmi3Status
fmi3GetInt32(fmi3Instance instance, const fmi3ValueReference valueReferences[],
    size_t nValueReferences, fmi3Int32 values[], size_t nValues)
{
    Instance* c = (Instance*)instance;
    size_t i;
    (void)nValues;
    if (!c) {
        return fmi3Error;
    }
    for (i = 0; i < nValueReferences; i++) {
        if (!clockedAccess(c, valueReferences[i])) {
            return fmi3Error;
        }
        switch (valueReferences[i]) {
        case 6:
            values[i] = c->count;
            break;
        case 7:
            values[i] = c->trigCount;
            break;
        default:
            return fmi3Error;
        }
    }
    return fmi3OK;
}
/*=============================================================================*/
fmi3Status
fmi3GetBinary(fmi3Instance instance, const fmi3ValueReference valueReferences[],
    size_t nValueReferences, size_t valueSizes[], fmi3Binary values[], size_t nValues)
{
    Instance* c = (Instance*)instance;
    size_t i;
    (void)nValues;
    if (!c) {
        return fmi3Error;
    }
    for (i = 0; i < nValueReferences; i++) {
        switch (valueReferences[i]) {
        case 9:
            valueSizes[i] = c->binInSize;
            values[i] = c->binIn;
            break;
        case 10:
            valueSizes[i] = c->binOutSize;
            values[i] = c->binOut;
            break;
        default:
            return fmi3Error;
        }
    }
    return fmi3OK;
}
/*=============================================================================*/
fmi3Status
fmi3SetBinary(fmi3Instance instance, const fmi3ValueReference valueReferences[],
    size_t nValueReferences, const size_t valueSizes[], const fmi3Binary values[], size_t nValues)
{
    Instance* c = (Instance*)instance;
    size_t i;
    (void)nValues;
    if (!c) {
        return fmi3Error;
    }
    for (i = 0; i < nValueReferences; i++) {
        size_t n = valueSizes[i] < BIN_MAX ? valueSizes[i] : BIN_MAX;
        if (valueReferences[i] != 9) {
            return fmi3Error;
        }
        if (n > 0) {
            memcpy(c->binIn, values[i], n);
        }
        c->binInSize = n;
        updateBinary(c);
    }
    return fmi3OK;
}
/*=============================================================================*/
fmi3Status
fmi3GetString(fmi3Instance instance, const fmi3ValueReference valueReferences[],
    size_t nValueReferences, fmi3String values[], size_t nValues)
{
    Instance* c = (Instance*)instance;
    size_t i;
    (void)nValues;
    if (!c) {
        return fmi3Error;
    }
    for (i = 0; i < nValueReferences; i++) {
        if (!clockedAccess(c, valueReferences[i])) {
            return fmi3Error;
        }
        switch (valueReferences[i]) {
        case 11:
            values[i] = c->tag;
            break;
        case 12:
            values[i] = c->label;
            break;
        default:
            return fmi3Error;
        }
    }
    return fmi3OK;
}
/*=============================================================================*/
fmi3Status
fmi3SetString(fmi3Instance instance, const fmi3ValueReference valueReferences[],
    size_t nValueReferences, const fmi3String values[], size_t nValues)
{
    Instance* c = (Instance*)instance;
    size_t i;
    (void)nValues;
    if (!c) {
        return fmi3Error;
    }
    for (i = 0; i < nValueReferences; i++) {
        if (valueReferences[i] != 11 || !clockedAccess(c, valueReferences[i])) {
            return fmi3Error;
        }
        snprintf(c->tag, sizeof(c->tag), "%s", values[i] ? values[i] : "");
    }
    return fmi3OK;
}
/*=============================================================================*/
fmi3Status
fmi3GetIntervalDecimal(fmi3Instance instance, const fmi3ValueReference valueReferences[],
    size_t nValueReferences, fmi3Float64 intervals[], fmi3IntervalQualifier qualifiers[])
{
    size_t i;
    if (!instance) {
        return fmi3Error;
    }
    for (i = 0; i < nValueReferences; i++) {
        if (valueReferences[i] != 1) {
            return fmi3Error;
        }
        intervals[i] = 0.2;
        qualifiers[i] = fmi3IntervalUnchanged;
    }
    return fmi3OK;
}
/*=============================================================================*/
fmi3Status
fmi3GetShiftDecimal(fmi3Instance instance, const fmi3ValueReference valueReferences[],
    size_t nValueReferences, fmi3Float64 shifts[])
{
    size_t i;
    if (!instance) {
        return fmi3Error;
    }
    for (i = 0; i < nValueReferences; i++) {
        shifts[i] = 0.0;
    }
    return fmi3OK;
}
/*=============================================================================*/
/* The operations this FMU does not use: conforming error stubs.               */
/*=============================================================================*/
#define UNUSED_GET(Name, T)                                                                        \
    fmi3Status Name(fmi3Instance instance, const fmi3ValueReference valueReferences[],             \
        size_t nValueReferences, T values[], size_t nValues)                                       \
    {                                                                                              \
        (void)instance;                                                                            \
        (void)valueReferences;                                                                     \
        (void)nValueReferences;                                                                    \
        (void)values;                                                                              \
        (void)nValues;                                                                             \
        return fmi3Error;                                                                          \
    }
#define UNUSED_SET(Name, T)                                                                        \
    fmi3Status Name(fmi3Instance instance, const fmi3ValueReference valueReferences[],             \
        size_t nValueReferences, const T values[], size_t nValues)                                 \
    {                                                                                              \
        (void)instance;                                                                            \
        (void)valueReferences;                                                                     \
        (void)nValueReferences;                                                                    \
        (void)values;                                                                              \
        (void)nValues;                                                                             \
        return fmi3Error;                                                                          \
    }
UNUSED_GET(fmi3GetFloat32, fmi3Float32)
UNUSED_GET(fmi3GetInt8, fmi3Int8)
UNUSED_GET(fmi3GetUInt8, fmi3UInt8)
UNUSED_GET(fmi3GetInt16, fmi3Int16)
UNUSED_GET(fmi3GetUInt16, fmi3UInt16)
UNUSED_GET(fmi3GetUInt32, fmi3UInt32)
UNUSED_GET(fmi3GetInt64, fmi3Int64)
UNUSED_GET(fmi3GetUInt64, fmi3UInt64)
UNUSED_GET(fmi3GetBoolean, fmi3Boolean)
UNUSED_SET(fmi3SetFloat32, fmi3Float32)
UNUSED_SET(fmi3SetInt8, fmi3Int8)
UNUSED_SET(fmi3SetUInt8, fmi3UInt8)
UNUSED_SET(fmi3SetInt16, fmi3Int16)
UNUSED_SET(fmi3SetUInt16, fmi3UInt16)
UNUSED_SET(fmi3SetInt32, fmi3Int32)
UNUSED_SET(fmi3SetUInt32, fmi3UInt32)
UNUSED_SET(fmi3SetInt64, fmi3Int64)
UNUSED_SET(fmi3SetUInt64, fmi3UInt64)
UNUSED_SET(fmi3SetBoolean, fmi3Boolean)
/*=============================================================================*/
fmi3Status
fmi3GetNumberOfVariableDependencies(
    fmi3Instance instance, fmi3ValueReference valueReference, size_t* nDependencies)
{
    (void)instance;
    (void)valueReference;
    (void)nDependencies;
    return fmi3Error;
}
fmi3Status
fmi3GetVariableDependencies(fmi3Instance instance, fmi3ValueReference dependent,
    size_t elementIndicesOfDependent[], fmi3ValueReference independents[],
    size_t elementIndicesOfIndependents[], fmi3DependencyKind dependencyKinds[],
    size_t nDependencies)
{
    (void)instance;
    (void)dependent;
    (void)elementIndicesOfDependent;
    (void)independents;
    (void)elementIndicesOfIndependents;
    (void)dependencyKinds;
    (void)nDependencies;
    return fmi3Error;
}
fmi3Status
fmi3GetFMUState(fmi3Instance instance, fmi3FMUState* FMUState)
{
    (void)instance;
    (void)FMUState;
    return fmi3Error;
}
fmi3Status
fmi3SetFMUState(fmi3Instance instance, fmi3FMUState FMUState)
{
    (void)instance;
    (void)FMUState;
    return fmi3Error;
}
fmi3Status
fmi3FreeFMUState(fmi3Instance instance, fmi3FMUState* FMUState)
{
    (void)instance;
    (void)FMUState;
    return fmi3Error;
}
fmi3Status
fmi3SerializedFMUStateSize(fmi3Instance instance, fmi3FMUState FMUState, size_t* size)
{
    (void)instance;
    (void)FMUState;
    (void)size;
    return fmi3Error;
}
fmi3Status
fmi3SerializeFMUState(
    fmi3Instance instance, fmi3FMUState FMUState, fmi3Byte serializedState[], size_t size)
{
    (void)instance;
    (void)FMUState;
    (void)serializedState;
    (void)size;
    return fmi3Error;
}
fmi3Status
fmi3DeserializeFMUState(
    fmi3Instance instance, const fmi3Byte serializedState[], size_t size, fmi3FMUState* FMUState)
{
    (void)instance;
    (void)serializedState;
    (void)size;
    (void)FMUState;
    return fmi3Error;
}
fmi3Status
fmi3GetDirectionalDerivative(fmi3Instance instance, const fmi3ValueReference unknowns[],
    size_t nUnknowns, const fmi3ValueReference knowns[], size_t nKnowns, const fmi3Float64 seed[],
    size_t nSeed, fmi3Float64 sensitivity[], size_t nSensitivity)
{
    (void)instance;
    (void)unknowns;
    (void)nUnknowns;
    (void)knowns;
    (void)nKnowns;
    (void)seed;
    (void)nSeed;
    (void)sensitivity;
    (void)nSensitivity;
    return fmi3Error;
}
fmi3Status
fmi3GetAdjointDerivative(fmi3Instance instance, const fmi3ValueReference unknowns[],
    size_t nUnknowns, const fmi3ValueReference knowns[], size_t nKnowns, const fmi3Float64 seed[],
    size_t nSeed, fmi3Float64 sensitivity[], size_t nSensitivity)
{
    (void)instance;
    (void)unknowns;
    (void)nUnknowns;
    (void)knowns;
    (void)nKnowns;
    (void)seed;
    (void)nSeed;
    (void)sensitivity;
    (void)nSensitivity;
    return fmi3Error;
}
fmi3Status
fmi3EnterConfigurationMode(fmi3Instance instance)
{
    (void)instance;
    return fmi3Error;
}
fmi3Status
fmi3ExitConfigurationMode(fmi3Instance instance)
{
    (void)instance;
    return fmi3Error;
}
fmi3Status
fmi3GetIntervalFraction(fmi3Instance instance, const fmi3ValueReference valueReferences[],
    size_t nValueReferences, fmi3UInt64 counters[], fmi3UInt64 resolutions[],
    fmi3IntervalQualifier qualifiers[])
{
    (void)instance;
    (void)valueReferences;
    (void)nValueReferences;
    (void)counters;
    (void)resolutions;
    (void)qualifiers;
    return fmi3Error;
}
fmi3Status
fmi3GetShiftFraction(fmi3Instance instance, const fmi3ValueReference valueReferences[],
    size_t nValueReferences, fmi3UInt64 counters[], fmi3UInt64 resolutions[])
{
    (void)instance;
    (void)valueReferences;
    (void)nValueReferences;
    (void)counters;
    (void)resolutions;
    return fmi3Error;
}
fmi3Status
fmi3SetIntervalDecimal(fmi3Instance instance, const fmi3ValueReference valueReferences[],
    size_t nValueReferences, const fmi3Float64 intervals[])
{
    (void)instance;
    (void)valueReferences;
    (void)nValueReferences;
    (void)intervals;
    return fmi3Error;
}
fmi3Status
fmi3SetIntervalFraction(fmi3Instance instance, const fmi3ValueReference valueReferences[],
    size_t nValueReferences, const fmi3UInt64 counters[], const fmi3UInt64 resolutions[])
{
    (void)instance;
    (void)valueReferences;
    (void)nValueReferences;
    (void)counters;
    (void)resolutions;
    return fmi3Error;
}
fmi3Status
fmi3SetShiftDecimal(fmi3Instance instance, const fmi3ValueReference valueReferences[],
    size_t nValueReferences, const fmi3Float64 shifts[])
{
    (void)instance;
    (void)valueReferences;
    (void)nValueReferences;
    (void)shifts;
    return fmi3Error;
}
fmi3Status
fmi3SetShiftFraction(fmi3Instance instance, const fmi3ValueReference valueReferences[],
    size_t nValueReferences, const fmi3UInt64 counters[], const fmi3UInt64 resolutions[])
{
    (void)instance;
    (void)valueReferences;
    (void)nValueReferences;
    (void)counters;
    (void)resolutions;
    return fmi3Error;
}
fmi3Status
fmi3CompletedIntegratorStep(fmi3Instance instance, fmi3Boolean noSetFMUStatePriorToCurrentPoint,
    fmi3Boolean* enterEventMode, fmi3Boolean* terminateSimulation)
{
    (void)noSetFMUStatePriorToCurrentPoint;
    if (!instance) {
        return fmi3Error;
    }
    *enterEventMode = fmi3False;
    *terminateSimulation = fmi3False;
    return fmi3OK;
}
fmi3Status
fmi3SetTime(fmi3Instance instance, fmi3Float64 time)
{
    Instance* c = (Instance*)instance;
    if (!c) {
        return fmi3Error;
    }
    c->time = time;
    if (CLOCKED_NX == 0) {
        c->y = time;
    }
    return fmi3OK;
}
fmi3Status
fmi3SetContinuousStates(
    fmi3Instance instance, const fmi3Float64 continuousStates[], size_t nContinuousStates)
{
    Instance* c = (Instance*)instance;
    if (!c || nContinuousStates != CLOCKED_NX) {
        return fmi3Error;
    }
    if (nContinuousStates > 0) {
        c->y = continuousStates[0];
    }
    return fmi3OK;
}
fmi3Status
fmi3GetContinuousStateDerivatives(
    fmi3Instance instance, fmi3Float64 derivatives[], size_t nContinuousStates)
{
    if (!instance || nContinuousStates != CLOCKED_NX) {
        return fmi3Error;
    }
    if (nContinuousStates > 0) {
        derivatives[0] = 1.0;
    }
    return fmi3OK;
}
fmi3Status
fmi3GetEventIndicators(
    fmi3Instance instance, fmi3Float64 eventIndicators[], size_t nEventIndicators)
{
    (void)eventIndicators;
    if (!instance || nEventIndicators != 0) {
        return fmi3Error;
    }
    return fmi3OK;
}
fmi3Status
fmi3GetContinuousStates(
    fmi3Instance instance, fmi3Float64 continuousStates[], size_t nContinuousStates)
{
    Instance* c = (Instance*)instance;
    if (!c || nContinuousStates != CLOCKED_NX) {
        return fmi3Error;
    }
    if (nContinuousStates > 0) {
        continuousStates[0] = c->y;
    }
    return fmi3OK;
}
fmi3Status
fmi3GetNominalsOfContinuousStates(
    fmi3Instance instance, fmi3Float64 nominals[], size_t nContinuousStates)
{
    if (!instance || nContinuousStates != CLOCKED_NX) {
        return fmi3Error;
    }
    if (nContinuousStates > 0) {
        nominals[0] = 1.0;
    }
    return fmi3OK;
}
fmi3Status
fmi3GetNumberOfEventIndicators(fmi3Instance instance, size_t* nEventIndicators)
{
    if (!instance) {
        return fmi3Error;
    }
    *nEventIndicators = 0;
    return fmi3OK;
}
fmi3Status
fmi3GetNumberOfContinuousStates(fmi3Instance instance, size_t* nContinuousStates)
{
    if (!instance) {
        return fmi3Error;
    }
    *nContinuousStates = CLOCKED_NX;
    return fmi3OK;
}
fmi3Status
fmi3EvaluateDiscreteStates(fmi3Instance instance)
{
    (void)instance;
    return fmi3Error;
}
fmi3Status
fmi3GetOutputDerivatives(fmi3Instance instance, const fmi3ValueReference valueReferences[],
    size_t nValueReferences, const fmi3Int32 orders[], fmi3Float64 values[], size_t nValues)
{
    (void)instance;
    (void)valueReferences;
    (void)nValueReferences;
    (void)orders;
    (void)values;
    (void)nValues;
    return fmi3Error;
}
/*=============================================================================*/
