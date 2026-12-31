//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#include <filesystem>
#include <fstream>
#include <mutex>
#include <regex>
#include <sstream>
#ifdef _MSC_VER
#include <process.h>
#else
#include <unistd.h>
#endif
#include "f2cBuiltin.hpp"
#include "Error.hpp"
#include "ErrorID.hpp"
#include "i18n.hpp"
#include "InputOutputArgumentsCheckers.hpp"
#include "characters_encoding.hpp"
#include "embedded_api.h"
//=============================================================================
using namespace Nelson;
//=============================================================================
static std::filesystem::path
toPath(const std::wstring& name)
{
#ifdef _MSC_VER
    return std::filesystem::path(name);
#else
    return std::filesystem::path(wstring_to_utf8(name));
#endif
}
//=============================================================================
static std::string
toUtf8(const std::filesystem::path& path)
{
#ifdef _MSC_VER
    return wstring_to_utf8(path.wstring());
#else
    return path.string();
#endif
}
//=============================================================================
static std::wstring
getStringArgument(const ArrayOfVector& argIn, int index)
{
    if (!argIn[index].isRowVectorCharacterArray() && !argIn[index].isScalarStringArray()) {
        Error(L"Nelson:f2c:stringExpected", _W("Input argument: string expected."));
    }
    return argIn[index].asWideString();
}
//=============================================================================
static std::string
readFile(const std::filesystem::path& path)
{
    std::ifstream file(path, std::ios::binary);
    std::ostringstream content;
    content << file.rdbuf();
    return content.str();
}
//=============================================================================
// splits the options, double quotes keep spaces
static std::vector<std::string>
splitOptions(const std::string& options)
{
    std::vector<std::string> result;
    std::string current;
    bool quoted = false;
    for (char c : options) {
        if (c == '"') {
            quoted = !quoted;
        } else if (!quoted && (c == ' ' || c == '\t')) {
            if (!current.empty()) {
                result.push_back(current);
                current.clear();
            }
        } else {
            current.push_back(c);
        }
    }
    if (!current.empty()) {
        result.push_back(current);
    }
    return result;
}
//=============================================================================
// adds EXPORTSYMBOL to all subroutines and functions of the C file
static void
exportSymbols(const std::filesystem::path& cFile)
{
    static const std::regex definition(
        "^(?:/\\* (?:Subroutine|Complex|Double Complex|Character) \\*/ \\w+|integer|doublereal|"
        "real|logical|shortlogical|shortint|logical1|integer1|longint|E_f) +\\w+_\\s*\\(");
    std::istringstream input(readFile(cFile));
    std::string output;
    std::string line;
    while (std::getline(input, line)) {
        if (std::regex_search(line, definition)) {
            output.append("EXPORTSYMBOL ");
        }
        output.append(line);
        output.push_back('\n');
    }
    std::ofstream file(cFile, std::ios::binary | std::ios::trunc);
    file << output;
}
//=============================================================================
ArrayOfVector
Nelson::F2CGateway::f2cBuiltin(int nLhs, const ArrayOfVector& argIn)
{
    nargoutcheck(nLhs, 0, 2);
    nargincheck(argIn, 2, 3);
    std::filesystem::path source = toPath(getStringArgument(argIn, 0));
    std::filesystem::path destination = toPath(getStringArgument(argIn, 1));
    std::error_code ec;
    if (!std::filesystem::is_regular_file(source, ec)) {
        Error(L"Nelson:f2c:inputArgument1ExistingFile2",
            _W("Input argument #1: existing file expected."));
    }
    if (!std::filesystem::is_directory(destination, ec)) {
        Error(L"Nelson:f2c:inputArgument2ExistingDirectory2",
            _W("Input argument #2: existing directory expected."));
    }
    std::vector<std::string> options;
    if (argIn.size() == 3) {
        options = splitOptions(wstring_to_utf8(getStringArgument(argIn, 2)));
    }
    std::filesystem::path temporary = std::filesystem::temp_directory_path();
    std::vector<std::string> arguments = { "f2c", toUtf8(source), "-E",
        "-d" + toUtf8(destination), "-T" + toUtf8(temporary) };
    for (const std::string& option : options) {
        // a second source file would make the translator fork the process
        if (option.size() < 2 || option[0] != '-') {
            Error(L"Nelson:f2c:invalidOption", _W("Input argument #3: option expected."));
        }
        arguments.push_back(option);
    }
    std::vector<char*> argv;
    for (std::string& argument : arguments) {
        argv.push_back(argument.data());
    }
    argv.push_back(nullptr);

    int exitCode = 0;
    std::string messages;
    {
        // the translator uses global variables
        static std::mutex mutex;
        std::lock_guard<std::mutex> lock(mutex);
#ifdef _MSC_VER
        int pid = _getpid();
#else
        int pid = static_cast<int>(getpid());
#endif
        std::filesystem::path log
            = temporary / ("nelson_f2c_" + std::to_string(pid) + ".log");
        exitCode = f2cTranslate(
            static_cast<int>(arguments.size()), argv.data(), toUtf8(log).c_str());
        messages = readFile(log);
        std::filesystem::remove(log, ec);
    }

    bool success = exitCode == 0;
    if (success) {
        std::filesystem::path cFile = destination / source.stem();
        cFile += ".c";
        if (std::filesystem::is_regular_file(cFile, ec)) {
            exportSymbols(cFile);
        }
    }
    ArrayOfVector retval;
    if (nLhs == 0) {
        if (!success) {
            Error(L"Nelson:f2c:conversionFailed", L"%s", utf8_to_wstring(messages));
        }
        return retval;
    }
    retval << ArrayOf::logicalScalar(success);
    if (nLhs == 2) {
        retval << ArrayOf::characterArray(success ? std::string() : messages);
    }
    return retval;
}
//=============================================================================
