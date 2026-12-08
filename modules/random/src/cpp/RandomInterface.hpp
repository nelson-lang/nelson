//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#pragma once
//=============================================================================
#include <string>
#include "Types.hpp"
//=============================================================================
namespace Nelson {
//=============================================================================
typedef enum
{
    RNG_DISTRIBUTION_ERROR = -1,
    RNG_DISTRIBUTION_UNIFORM_REAL = 0,
    RNG_DISTRIBUTION_UNIFORM_INT,
    RNG_DISTRIBUTION_NORMAL
} RNG_DISTRIBUTION_TYPE;
//=============================================================================
typedef enum
{
    RNG_NORMAL_ZIGGURAT = 0,
    RNG_NORMAL_POLAR,
    RNG_NORMAL_INVERSION
} RNG_NORMAL_TRANSFORM;
//=============================================================================
class RandomInterface
{
public:
    RandomInterface();
    virtual ~RandomInterface();

    virtual std::wstring
    getGeneratorName()
        = 0;

    virtual void
    getValuesAsDouble(double* ar, indexType nbElements, indexType lastDim,
        RNG_DISTRIBUTION_TYPE _type = RNG_DISTRIBUTION_UNIFORM_REAL)
        = 0;
    virtual void
    getValuesAsSingle(single* ar, indexType nbElements, indexType lastDim,
        RNG_DISTRIBUTION_TYPE _type = RNG_DISTRIBUTION_UNIFORM_REAL)
        = 0;

    virtual void
    setMinMaxUniformIntDistribution(int64 _min, int64 _max)
        = 0;
    virtual void
    getMinMaxUniformIntDistribution(int64& _min, int64& _max)
        = 0;

    virtual size_t
    getStateSize()
        = 0;

    virtual void
    setState(const uint32* _state, size_t len)
        = 0;

    virtual void
    setSeed(uint32 _seed)
        = 0;

    virtual uint32
    getSeed()
        = 0;

    // Engines that choose how normal values are made from uniform values
    // return true; the others keep their own method and return false.
    virtual bool
    setNormalTransform(RNG_NORMAL_TRANSFORM transform)
    {
        return false;
    }
    virtual bool
    getNormalTransform(RNG_NORMAL_TRANSFORM& transform)
    {
        return false;
    }
    // Second value of the last polar pair, returned by the next normal draw.
    virtual void
    setCachedNormal(bool hasValue, double value)
    {
    }
    virtual bool
    getCachedNormal(double& value)
    {
        return false;
    }
    // Moves a freshly seeded engine to the start of a stream and substream
    // (both one-based). Returns false when the engine has none.
    virtual bool
    setStreamPosition(uint64 streamIndex, uint64 substream)
    {
        return false;
    }
    // Number of streams, stream and substream (one-based) the engine stands
    // for, as given; the engine does not move. False when the engine has none.
    virtual void
    setStreamLayout(uint64 numStreams, uint64 streamIndex, uint64 substream)
    {
    }
    virtual bool
    getStreamLayout(uint64& numStreams, uint64& streamIndex, uint64& substream)
    {
        return false;
    }
    // Spelling of the generator name given to the stream the engine stands
    // for ('' for the standard name). A new seed keeps it.
    void
    setStreamTypeName(const std::wstring& name)
    {
        streamTypeName = name;
    }
    const std::wstring&
    getStreamTypeName() const
    {
        return streamTypeName;
    }

private:
    std::wstring streamTypeName;
};
//=============================================================================
} // namespace Nelson
//=============================================================================
