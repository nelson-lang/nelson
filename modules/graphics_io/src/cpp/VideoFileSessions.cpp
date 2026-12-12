//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#include <map>
#include <mutex>
#include "VideoFileSessions.hpp"
//=============================================================================
namespace Nelson {
//=============================================================================
static std::mutex sessionsMutex;
static uint64_t lastId = 0;
static std::map<uint64_t, std::unique_ptr<VideoFileWriter>> writers;
static std::map<uint64_t, std::unique_ptr<VideoFileReader>> readers;
//=============================================================================
uint64_t
VideoFileSessions::addWriter(std::unique_ptr<VideoFileWriter> writer)
{
    std::lock_guard<std::mutex> lock(sessionsMutex);
    writers[++lastId] = std::move(writer);
    return lastId;
}
//=============================================================================
VideoFileWriter*
VideoFileSessions::writer(uint64_t id)
{
    std::lock_guard<std::mutex> lock(sessionsMutex);
    auto found = writers.find(id);
    return found == writers.end() ? nullptr : found->second.get();
}
//=============================================================================
bool
VideoFileSessions::closeWriter(uint64_t id, std::string& error)
{
    std::unique_ptr<VideoFileWriter> writer;
    {
        std::lock_guard<std::mutex> lock(sessionsMutex);
        auto found = writers.find(id);
        if (found == writers.end()) {
            return true;
        }
        writer = std::move(found->second);
        writers.erase(found);
    }
    return writer->close(error);
}
//=============================================================================
uint64_t
VideoFileSessions::addReader(std::unique_ptr<VideoFileReader> reader)
{
    std::lock_guard<std::mutex> lock(sessionsMutex);
    readers[++lastId] = std::move(reader);
    return lastId;
}
//=============================================================================
VideoFileReader*
VideoFileSessions::reader(uint64_t id)
{
    std::lock_guard<std::mutex> lock(sessionsMutex);
    auto found = readers.find(id);
    return found == readers.end() ? nullptr : found->second.get();
}
//=============================================================================
void
VideoFileSessions::closeReader(uint64_t id)
{
    std::lock_guard<std::mutex> lock(sessionsMutex);
    readers.erase(id);
}
//=============================================================================
} // namespace Nelson
//=============================================================================
