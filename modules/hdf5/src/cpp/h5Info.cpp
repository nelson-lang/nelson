//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#ifndef H5_BUILT_AS_DYNAMIC_LIB
#define H5_BUILT_AS_DYNAMIC_LIB
#endif
#include <hdf5.h>
#include <algorithm>
#include <limits>
#include <map>
#include <string>
#include <vector>
#include "h5Info.hpp"
#include "h5ReadString.hpp"
#include "h5ReadInteger.hpp"
#include "h5ReadFloat.hpp"
#include "h5ReadBitfield.hpp"
#include "h5ReadOpaque.hpp"
#include "h5ReadEnum.hpp"
#include "h5ReadArray.hpp"
#include "h5ReadCompound.hpp"
#include "h5ReadVlen.hpp"
#include "h5ReadReference.hpp"
#include "characters_encoding.hpp"
#include "FileSystemWrapper.hpp"
#include "Error.hpp"
#include "ErrorID.hpp"
#include "NelsonException.hpp"
#include "i18n.hpp"
//=============================================================================
namespace Nelson {
//=============================================================================
namespace {
    //=============================================================================
    // Closes an HDF5 identifier when it goes out of scope.
    class H5Handle
    {
    public:
        using CloseFunction = herr_t (*)(hid_t);
        H5Handle(hid_t identifier, CloseFunction closeFunction)
            : identifier(identifier), closeFunction(closeFunction)
        {
        }
        ~H5Handle()
        {
            if (identifier >= 0) {
                closeFunction(identifier);
            }
        }
        H5Handle(const H5Handle&) = delete;
        H5Handle&
        operator=(const H5Handle&)
            = delete;
        [[nodiscard]] hid_t
        get() const
        {
            return identifier;
        }
        [[nodiscard]] bool
        valid() const
        {
            return identifier >= 0;
        }

    private:
        hid_t identifier;
        CloseFunction closeFunction;
    };
    //=============================================================================
    // Collects the elements of a struct array, one list of values per field.
    class StructArrayBuilder
    {
    public:
        explicit StructArrayBuilder(const stringVector& fieldNames)
            : names(fieldNames), columns(fieldNames.size())
        {
        }
        void
        add(const ArrayOfVector& values)
        {
            for (size_t k = 0; k < names.size(); ++k) {
                columns[k].push_back(values[k]);
            }
            count++;
        }
        // N-by-1 struct array, or [] when no element was added
        ArrayOf
        build()
        {
            if (count == 0) {
                return ArrayOf::empty(0, 0);
            }
            Dimensions dims(count, 1);
            auto* elements = static_cast<ArrayOf*>(
                ArrayOf::allocateArrayOf(NLS_STRUCT_ARRAY, dims.elementCount(), names, false));
            ArrayOf result = ArrayOf(NLS_STRUCT_ARRAY, dims, elements, false, names);
            for (size_t k = 0; k < names.size(); ++k) {
                result.setFieldAsList(names[k], columns[k]);
            }
            return result;
        }

    private:
        stringVector names;
        std::vector<ArrayOfVector> columns;
        indexType count = 0;
    };
    //=============================================================================
    // Objects already described, by identity: a second hard link to one of them
    // is reported as a link, which also stops on cyclic groups.
    using VisitedObjects = std::map<std::string, std::string>;
    //=============================================================================
    const stringVector GROUP_FIELDS
        = { "Name", "Groups", "Datasets", "Datatypes", "Links", "Attributes" };
    const stringVector DATASET_FIELDS
        = { "Name", "Datatype", "Dataspace", "ChunkSize", "FillValue", "Filters", "Attributes" };
    const stringVector DATATYPE_FIELDS = { "Name", "Class", "Type", "Size", "Attributes" };
    const stringVector DATASPACE_FIELDS = { "Size", "MaxSize", "Type" };
    const stringVector ATTRIBUTE_FIELDS = { "Name", "Datatype", "Dataspace", "Value" };
    const stringVector LINK_FIELDS = { "Name", "Type", "Value" };
    const stringVector FILTER_FIELDS = { "Name", "Data" };
    //=============================================================================
    ArrayOf
    text(const std::string& utf8Text)
    {
        return ArrayOf::characterArray(utf8_to_wstring(utf8Text));
    }
    //=============================================================================
    ArrayOf
    noValue()
    {
        return ArrayOf::empty(0, 0);
    }
    //=============================================================================
    ArrayOf
    cellOfText(const std::vector<std::string>& values)
    {
        Dimensions dims(1, values.size());
        if (values.empty()) {
            return ArrayOf::emptyCell(dims);
        }
        auto* elements = static_cast<ArrayOf*>(
            ArrayOf::allocateArrayOf(NLS_CELL_ARRAY, values.size(), stringVector(), false));
        for (size_t k = 0; k < values.size(); ++k) {
            elements[k] = text(values[k]);
        }
        return ArrayOf(NLS_CELL_ARRAY, dims, elements);
    }
    //=============================================================================
    // HDF5 dimensions are listed in row-major order: they are reversed, as the
    // data read from the file is.
    ArrayOf
    reversedDimensions(const std::vector<hsize_t>& dims)
    {
        std::vector<double> values(dims.size());
        for (size_t k = 0; k < dims.size(); ++k) {
            hsize_t value = dims[dims.size() - 1 - k];
            values[k] = (value == H5S_UNLIMITED) ? std::numeric_limits<double>::infinity()
                                                 : static_cast<double>(value);
        }
        return ArrayOf::doubleRowVector(values);
    }
    //=============================================================================
    std::string
    normalizeLocation(const std::wstring& location)
    {
        if (location.empty()) {
            return "/";
        }
        std::string utf8Location = wstring_to_utf8(location);
        if (utf8Location.empty() || utf8Location.front() != '/') {
            Error(L"Nelson:hdf5:invalidLocationPath", L"Second argument must start with '/'.");
        }
        while (utf8Location.size() > 1 && utf8Location.back() == '/') {
            utf8Location.pop_back();
        }
        return utf8Location;
    }
    //=============================================================================
    hid_t
    openValidHdf5File(const std::wstring& filename, std::wstring& fullFilename)
    {
        if (filename.empty()) {
            Error(L"Nelson:hdf5:invalidFilename", L"Valid %s expected.", L"filename");
        }
        FileSystemWrapper::Path hdf5Filename(filename);
        bool permissionDenied = false;
        bool fileExists = FileSystemWrapper::Path::is_regular_file(hdf5Filename, permissionDenied);
        if (!fileExists) {
            if (permissionDenied) {
                Error(L"Nelson:hdf5:permissionDenied", L"Permission denied.");
            }
            Error(L"Nelson:hdf5:fileDoesNotExist", L"File does not exist.");
        }
        std::string utf8Filename = wstring_to_utf8(hdf5Filename.wstring());
        if (!H5Fis_hdf5(utf8Filename.c_str())) {
            Error(L"Nelson:hdf5:notHdf5File", L"HDF5 format file expected.");
        }
        hid_t fid = H5Fopen(utf8Filename.c_str(), H5F_ACC_RDONLY, H5P_DEFAULT);
        if (fid == H5I_INVALID_HID) {
            Error(L"Nelson:hdf5:openFailed", L"Open file failed.");
        }
        fullFilename = FileSystemWrapper::Path::absolute(hdf5Filename).wstring();
        return fid;
    }
    //=============================================================================
    std::string
    joinPath(const std::string& parent, const std::string& name)
    {
        if (parent == "/") {
            return "/" + name;
        }
        return parent + "/" + name;
    }
    //=============================================================================
    std::string
    lastPathComponent(const std::string& path)
    {
        size_t position = path.find_last_of('/');
        if (position == std::string::npos || position + 1 >= path.size()) {
            return path;
        }
        return path.substr(position + 1);
    }
    //=============================================================================
    bool
    objectInfo(hid_t object, H5O_info_t& info)
    {
#if H5_VERSION_GE(1, 12, 0)
        return H5Oget_info3(object, &info, H5O_INFO_BASIC | H5O_INFO_NUM_ATTRS) >= 0;
#else
        return H5Oget_info(object, &info) >= 0;
#endif
    }
    //=============================================================================
    bool
    objectInfoByName(hid_t location, const std::string& name, H5O_info_t& info)
    {
#if H5_VERSION_GE(1, 12, 0)
        return H5Oget_info_by_name3(location, name.c_str(), &info, H5O_INFO_BASIC, H5P_DEFAULT)
            >= 0;
#else
        return H5Oget_info_by_name(location, name.c_str(), &info, H5P_DEFAULT) >= 0;
#endif
    }
    //=============================================================================
    std::string
    objectKey(const H5O_info_t& info)
    {
        std::string key(reinterpret_cast<const char*>(&info.fileno), sizeof(info.fileno));
#if H5_VERSION_GE(1, 12, 0)
        key.append(reinterpret_cast<const char*>(&info.token), sizeof(info.token));
#else
        key.append(reinterpret_cast<const char*>(&info.addr), sizeof(info.addr));
#endif
        return key;
    }
    //=============================================================================
    bool
    linkDetails(hid_t group, const std::string& name, H5L_type_t& type, size_t& valueSize)
    {
#if H5_VERSION_GE(1, 12, 0)
        H5L_info2_t info;
        if (H5Lget_info2(group, name.c_str(), &info, H5P_DEFAULT) < 0) {
            return false;
        }
#else
        H5L_info_t info;
        if (H5Lget_info(group, name.c_str(), &info, H5P_DEFAULT) < 0) {
            return false;
        }
#endif
        type = info.type;
        valueSize = (type == H5L_TYPE_HARD) ? 0 : info.u.val_size;
        return true;
    }
    //=============================================================================
    std::vector<std::string>
    linkNames(hid_t group)
    {
        std::vector<std::string> names;
        H5G_info_t info;
        if (H5Gget_info(group, &info) < 0) {
            return names;
        }
        names.reserve(static_cast<size_t>(info.nlinks));
        for (hsize_t i = 0; i < info.nlinks; ++i) {
            ssize_t length = H5Lget_name_by_idx(
                group, ".", H5_INDEX_NAME, H5_ITER_INC, i, nullptr, 0, H5P_DEFAULT);
            if (length < 0) {
                continue;
            }
            std::string name(static_cast<size_t>(length) + 1, '\0');
            H5Lget_name_by_idx(
                group, ".", H5_INDEX_NAME, H5_ITER_INC, i, name.data(), name.size(), H5P_DEFAULT);
            name.resize(static_cast<size_t>(length));
            names.push_back(name);
        }
        std::sort(names.begin(), names.end());
        return names;
    }
    //=============================================================================
    std::vector<std::string>
    attributeNames(hid_t object)
    {
        std::vector<std::string> names;
        H5O_info_t info;
        if (!objectInfo(object, info)) {
            return names;
        }
        names.reserve(static_cast<size_t>(info.num_attrs));
        for (hsize_t i = 0; i < info.num_attrs; ++i) {
            ssize_t length = H5Aget_name_by_idx(
                object, ".", H5_INDEX_NAME, H5_ITER_INC, i, nullptr, 0, H5P_DEFAULT);
            if (length < 0) {
                continue;
            }
            std::string name(static_cast<size_t>(length) + 1, '\0');
            H5Aget_name_by_idx(
                object, ".", H5_INDEX_NAME, H5_ITER_INC, i, name.data(), name.size(), H5P_DEFAULT);
            name.resize(static_cast<size_t>(length));
            names.push_back(name);
        }
        std::sort(names.begin(), names.end());
        return names;
    }
    //=============================================================================
    std::string
    className(H5T_class_t typeClass)
    {
        switch (typeClass) {
        case H5T_INTEGER:
            return "H5T_INTEGER";
        case H5T_FLOAT:
            return "H5T_FLOAT";
        case H5T_TIME:
            return "H5T_TIME";
        case H5T_STRING:
            return "H5T_STRING";
        case H5T_BITFIELD:
            return "H5T_BITFIELD";
        case H5T_OPAQUE:
            return "H5T_OPAQUE";
        case H5T_COMPOUND:
            return "H5T_COMPOUND";
        case H5T_REFERENCE:
            return "H5T_REFERENCE";
        case H5T_ENUM:
            return "H5T_ENUM";
        case H5T_VLEN:
            return "H5T_VLEN";
        case H5T_ARRAY:
            return "H5T_ARRAY";
        default:
            return "H5T_NO_CLASS";
        }
    }
    //=============================================================================
    // Name of the predefined type an atomic type is equivalent to.
    std::string
    atomicTypeName(hid_t type)
    {
        H5T_class_t typeClass = H5Tget_class(type);
        std::string bits = std::to_string(H5Tget_size(type) * 8);
        std::string order = (H5Tget_order(type) == H5T_ORDER_BE) ? "BE" : "LE";
        switch (typeClass) {
        case H5T_INTEGER:
            return std::string("H5T_STD_") + (H5Tget_sign(type) == H5T_SGN_NONE ? "U" : "I") + bits
                + order;
        case H5T_FLOAT:
            return "H5T_IEEE_F" + bits + order;
        case H5T_BITFIELD:
            return "H5T_STD_B" + bits + order;
        case H5T_TIME:
            return "H5T_UNIX_D" + bits + order;
        case H5T_REFERENCE:
            if (H5Tequal(type, H5T_STD_REF_OBJ) > 0) {
                return "H5T_STD_REF_OBJ";
            }
            if (H5Tequal(type, H5T_STD_REF_DSETREG) > 0) {
                return "H5T_STD_REF_DSETREG";
            }
            return "H5T_STD_REF";
        default:
            return className(typeClass);
        }
    }
    //=============================================================================
    ArrayOf
    datatypeInfo(hid_t type, const std::string& name, const ArrayOf& attributes);
    //=============================================================================
    ArrayOf
    stringTypeDetails(hid_t type)
    {
        ArrayOf length = (H5Tis_variable_str(type) > 0)
            ? text("H5T_VARIABLE")
            : ArrayOf::doubleScalar(static_cast<double>(H5Tget_size(type)));
        std::string padding;
        switch (H5Tget_strpad(type)) {
        case H5T_STR_NULLPAD:
            padding = "H5T_STR_NULLPAD";
            break;
        case H5T_STR_SPACEPAD:
            padding = "H5T_STR_SPACEPAD";
            break;
        default:
            padding = "H5T_STR_NULLTERM";
            break;
        }
        std::string characterSet
            = (H5Tget_cset(type) == H5T_CSET_UTF8) ? "H5T_CSET_UTF8" : "H5T_CSET_ASCII";
        ArrayOfVector values;
        values << length;
        values << text(padding);
        values << text(characterSet);
        values << text("H5T_C_S1");
        return ArrayOf::structScalar(
            stringVector({ "Length", "Padding", "CharacterSet", "CharacterType" }), values);
    }
    //=============================================================================
    ArrayOf
    compoundTypeDetails(hid_t type)
    {
        StructArrayBuilder members(stringVector({ "Name", "Datatype" }));
        int count = H5Tget_nmembers(type);
        for (int k = 0; k < count; ++k) {
            char* memberName = H5Tget_member_name(type, static_cast<unsigned>(k));
            H5Handle memberType(H5Tget_member_type(type, static_cast<unsigned>(k)), H5Tclose);
            std::string name = (memberName != nullptr) ? memberName : "";
            if (memberName != nullptr) {
                H5free_memory(memberName);
            }
            if (!memberType.valid()) {
                continue;
            }
            ArrayOfVector values;
            values << text(name);
            values << datatypeInfo(memberType.get(), "", noValue());
            members.add(values);
        }
        ArrayOfVector values;
        values << members.build();
        return ArrayOf::structScalar(stringVector({ "Member" }), values);
    }
    //=============================================================================
    ArrayOf
    enumTypeDetails(hid_t type)
    {
        H5Handle baseType(H5Tget_super(type), H5Tclose);
        StructArrayBuilder members(stringVector({ "Name", "Value" }));
        int count = H5Tget_nmembers(type);
        size_t valueSize = std::max<size_t>(H5Tget_size(type), sizeof(long long));
        for (int k = 0; k < count; ++k) {
            char* memberName = H5Tget_member_name(type, static_cast<unsigned>(k));
            std::string name = (memberName != nullptr) ? memberName : "";
            if (memberName != nullptr) {
                H5free_memory(memberName);
            }
            // the value comes in the layout of the base type
            std::vector<unsigned char> buffer(valueSize, 0);
            double value = 0.;
            if (baseType.valid()
                && H5Tget_member_value(type, static_cast<unsigned>(k), buffer.data()) >= 0
                && H5Tconvert(
                       baseType.get(), H5T_NATIVE_LLONG, 1, buffer.data(), nullptr, H5P_DEFAULT)
                    >= 0) {
                long long converted = 0;
                std::copy(buffer.begin(), buffer.begin() + sizeof(long long),
                    reinterpret_cast<unsigned char*>(&converted));
                value = static_cast<double>(converted);
            }
            ArrayOfVector values;
            values << text(name);
            values << ArrayOf::doubleScalar(value);
            members.add(values);
        }
        ArrayOfVector values;
        values << text(baseType.valid() ? atomicTypeName(baseType.get()) : "");
        values << members.build();
        return ArrayOf::structScalar(stringVector({ "Type", "Member" }), values);
    }
    //=============================================================================
    ArrayOf
    arrayTypeDetails(hid_t type)
    {
        H5Handle baseType(H5Tget_super(type), H5Tclose);
        int rank = H5Tget_array_ndims(type);
        std::vector<hsize_t> dims(static_cast<size_t>(std::max(rank, 0)));
        if (rank > 0) {
            H5Tget_array_dims2(type, dims.data());
        }
        ArrayOfVector values;
        values << (baseType.valid() ? datatypeInfo(baseType.get(), "", noValue()) : noValue());
        values << reversedDimensions(dims);
        return ArrayOf::structScalar(stringVector({ "Datatype", "Dimensions" }), values);
    }
    //=============================================================================
    // Type field of a datatype: a name for an atomic type, a struct otherwise.
    ArrayOf
    datatypeDetails(hid_t type)
    {
        switch (H5Tget_class(type)) {
        case H5T_STRING:
            return stringTypeDetails(type);
        case H5T_COMPOUND:
            return compoundTypeDetails(type);
        case H5T_ENUM:
            return enumTypeDetails(type);
        case H5T_ARRAY:
            return arrayTypeDetails(type);
        case H5T_VLEN: {
            H5Handle baseType(H5Tget_super(type), H5Tclose);
            return baseType.valid() ? datatypeInfo(baseType.get(), "", noValue()) : noValue();
        }
        case H5T_OPAQUE: {
            char* tag = H5Tget_tag(type);
            std::string value = (tag != nullptr) ? tag : "";
            if (tag != nullptr) {
                H5free_memory(tag);
            }
            return text(value);
        }
        default:
            return text(atomicTypeName(type));
        }
    }
    //=============================================================================
    ArrayOfVector
    datatypeValues(hid_t type, const std::string& name, const ArrayOf& attributes)
    {
        ArrayOfVector values;
        values << text(name);
        values << text(className(H5Tget_class(type)));
        values << datatypeDetails(type);
        values << ArrayOf::doubleScalar(static_cast<double>(H5Tget_size(type)));
        values << attributes;
        return values;
    }
    //=============================================================================
    ArrayOf
    datatypeInfo(hid_t type, const std::string& name, const ArrayOf& attributes)
    {
        return ArrayOf::structScalar(DATATYPE_FIELDS, datatypeValues(type, name, attributes));
    }
    //=============================================================================
    ArrayOf
    dataspaceInfo(hid_t space)
    {
        ArrayOfVector values;
        switch (H5Sget_simple_extent_type(space)) {
        case H5S_SCALAR:
            values << ArrayOf::doubleScalar(1.);
            values << ArrayOf::doubleScalar(1.);
            values << text("scalar");
            break;
        case H5S_NULL:
            values << ArrayOf::doubleScalar(0.);
            values << ArrayOf::doubleScalar(0.);
            values << text("null");
            break;
        default: {
            int rank = H5Sget_simple_extent_ndims(space);
            std::vector<hsize_t> dims(static_cast<size_t>(std::max(rank, 0)));
            std::vector<hsize_t> maxDims(dims.size());
            if (rank > 0) {
                H5Sget_simple_extent_dims(space, dims.data(), maxDims.data());
            }
            values << reversedDimensions(dims);
            values << reversedDimensions(maxDims);
            values << text("simple");
        } break;
        }
        return ArrayOf::structScalar(DATASPACE_FIELDS, values);
    }
    //=============================================================================
    // Value of an attribute, [] when its type cannot be read.
    ArrayOf
    attributeValue(hid_t attribute, hid_t type, hid_t space)
    {
        ArrayOf value;
        std::wstring errorMessage;
        try {
            switch (H5Tget_class(type)) {
            case H5T_STRING:
                value = h5ReadString(attribute, type, space, true, errorMessage);
                break;
            case H5T_INTEGER:
                value = h5ReadInteger(attribute, type, space, true, errorMessage);
                break;
            case H5T_FLOAT:
                value = h5ReadFloat(attribute, type, space, true, errorMessage);
                break;
            case H5T_BITFIELD:
                value = h5ReadBitfield(attribute, type, space, true, errorMessage);
                break;
            case H5T_OPAQUE:
                value = h5ReadOpaque(attribute, type, space, true, errorMessage);
                break;
            case H5T_COMPOUND:
                value = h5ReadCompound(attribute, type, space, true, errorMessage);
                break;
            case H5T_REFERENCE:
                value = h5ReadReference(attribute, type, space, true, errorMessage);
                break;
            case H5T_ENUM:
                value = h5ReadEnum(attribute, type, space, true, errorMessage);
                break;
            case H5T_VLEN:
                value = h5ReadVlen(attribute, type, space, true, errorMessage);
                break;
            case H5T_ARRAY:
                value = h5ReadArray(attribute, type, space, true, errorMessage);
                break;
            default:
                return noValue();
            }
        } catch (const NelsonException&) {
            return noValue();
        }
        if (!errorMessage.empty()) {
            return noValue();
        }
        return value;
    }
    //=============================================================================
    ArrayOf
    attributesInfo(hid_t object)
    {
        StructArrayBuilder attributes(ATTRIBUTE_FIELDS);
        for (const std::string& name : attributeNames(object)) {
            H5Handle attribute(H5Aopen(object, name.c_str(), H5P_DEFAULT), H5Aclose);
            if (!attribute.valid()) {
                continue;
            }
            H5Handle type(H5Aget_type(attribute.get()), H5Tclose);
            H5Handle space(H5Aget_space(attribute.get()), H5Sclose);
            if (!type.valid() || !space.valid()) {
                continue;
            }
            ArrayOfVector values;
            values << text(name);
            values << datatypeInfo(type.get(), "", noValue());
            values << dataspaceInfo(space.get());
            values << attributeValue(attribute.get(), type.get(), space.get());
            attributes.add(values);
        }
        return attributes.build();
    }
    //=============================================================================
    ArrayOf
    chunkSizeInfo(hid_t propertyList, hid_t space)
    {
        if (H5Pget_layout(propertyList) != H5D_CHUNKED) {
            return noValue();
        }
        int rank = H5Sget_simple_extent_ndims(space);
        if (rank <= 0) {
            return noValue();
        }
        std::vector<hsize_t> dims(static_cast<size_t>(rank));
        if (H5Pget_chunk(propertyList, rank, dims.data()) < 0) {
            return noValue();
        }
        return reversedDimensions(dims);
    }
    //=============================================================================
    template <class T>
    bool
    readFillValue(hid_t propertyList, hid_t memoryType, T& value)
    {
        return H5Pget_fill_value(propertyList, memoryType, &value) >= 0;
    }
    //=============================================================================
    ArrayOf
    integerFillValue(hid_t propertyList, hid_t type)
    {
        bool isSigned = (H5Tget_sign(type) != H5T_SGN_NONE);
        switch (H5Tget_size(type)) {
        case 1: {
            if (isSigned) {
                int8 value = 0;
                return readFillValue(propertyList, H5T_NATIVE_INT8, value)
                    ? ArrayOf::int8Scalar(value)
                    : noValue();
            }
            uint8 value = 0;
            return readFillValue(propertyList, H5T_NATIVE_UINT8, value)
                ? ArrayOf::uint8Scalar(value)
                : noValue();
        }
        case 2: {
            if (isSigned) {
                int16 value = 0;
                return readFillValue(propertyList, H5T_NATIVE_INT16, value)
                    ? ArrayOf::int16Scalar(value)
                    : noValue();
            }
            uint16 value = 0;
            return readFillValue(propertyList, H5T_NATIVE_UINT16, value)
                ? ArrayOf::uint16Scalar(value)
                : noValue();
        }
        case 4: {
            if (isSigned) {
                int32 value = 0;
                return readFillValue(propertyList, H5T_NATIVE_INT32, value)
                    ? ArrayOf::int32Scalar(value)
                    : noValue();
            }
            uint32 value = 0;
            return readFillValue(propertyList, H5T_NATIVE_UINT32, value)
                ? ArrayOf::uint32Scalar(value)
                : noValue();
        }
        case 8: {
            if (isSigned) {
                int64 value = 0;
                return readFillValue(propertyList, H5T_NATIVE_INT64, value)
                    ? ArrayOf::int64Scalar(value)
                    : noValue();
            }
            uint64 value = 0;
            return readFillValue(propertyList, H5T_NATIVE_UINT64, value)
                ? ArrayOf::uint64Scalar(value)
                : noValue();
        }
        default:
            return noValue();
        }
    }
    //=============================================================================
    // Fill value of a dataset: a scalar for integer and floating-point types, a
    // character vector for fixed-length strings, [] otherwise.
    ArrayOf
    fillValueInfo(hid_t propertyList, hid_t type)
    {
        H5D_fill_value_t status = H5D_FILL_VALUE_UNDEFINED;
        if (H5Pfill_value_defined(propertyList, &status) < 0
            || status == H5D_FILL_VALUE_UNDEFINED) {
            return noValue();
        }
        switch (H5Tget_class(type)) {
        case H5T_INTEGER:
            return integerFillValue(propertyList, type);
        case H5T_FLOAT: {
            if (H5Tget_size(type) == sizeof(float)) {
                float value = 0.F;
                return readFillValue(propertyList, H5T_NATIVE_FLOAT, value)
                    ? ArrayOf::singleScalar(value)
                    : noValue();
            }
            double value = 0.;
            return readFillValue(propertyList, H5T_NATIVE_DOUBLE, value)
                ? ArrayOf::doubleScalar(value)
                : noValue();
        }
        case H5T_STRING: {
            if (H5Tis_variable_str(type) > 0) {
                return text("");
            }
            std::vector<char> buffer(H5Tget_size(type) + 1, '\0');
            if (H5Pget_fill_value(propertyList, type, buffer.data()) < 0) {
                return text("");
            }
            return text(std::string(buffer.data()));
        }
        default:
            return noValue();
        }
    }
    //=============================================================================
    std::string
    filterName(H5Z_filter_t filter, const std::string& registeredName)
    {
        switch (filter) {
        case H5Z_FILTER_DEFLATE:
            return "deflate";
        case H5Z_FILTER_SHUFFLE:
            return "shuffle";
        case H5Z_FILTER_FLETCHER32:
            return "fletcher32";
        case H5Z_FILTER_SZIP:
            return "szip";
        case H5Z_FILTER_NBIT:
            return "nbit";
        case H5Z_FILTER_SCALEOFFSET:
            return "scaleoffset";
        default:
            return registeredName.empty() ? "unrecognized filter" : registeredName;
        }
    }
    //=============================================================================
    ArrayOf
    filtersInfo(hid_t propertyList)
    {
        StructArrayBuilder filters(FILTER_FIELDS);
        int count = H5Pget_nfilters(propertyList);
        for (int k = 0; k < count; ++k) {
            unsigned int flags = 0;
            unsigned int configuration = 0;
            std::vector<unsigned int> data(32, 0);
            size_t dataCount = data.size();
            char name[256] = { 0 };
            H5Z_filter_t filter = H5Pget_filter2(propertyList, static_cast<unsigned>(k), &flags,
                &dataCount, data.data(), sizeof(name) - 1, name, &configuration);
            if (filter >= 0 && dataCount > data.size()) {
                data.assign(dataCount, 0);
                filter = H5Pget_filter2(propertyList, static_cast<unsigned>(k), &flags, &dataCount,
                    data.data(), sizeof(name) - 1, name, &configuration);
            }
            if (filter < 0) {
                continue;
            }
            dataCount = std::min(dataCount, data.size());
            ArrayOf clientData = noValue();
            if (dataCount > 0) {
                std::vector<double> values(data.begin(), data.begin() + dataCount);
                clientData = ArrayOf::doubleRowVector(values);
            }
            ArrayOfVector values;
            values << text(filterName(filter, name));
            values << clientData;
            filters.add(values);
        }
        return filters.build();
    }
    //=============================================================================
    ArrayOfVector
    datasetValues(hid_t dataset, const std::string& name)
    {
        H5Handle type(H5Dget_type(dataset), H5Tclose);
        H5Handle space(H5Dget_space(dataset), H5Sclose);
        H5Handle propertyList(H5Dget_create_plist(dataset), H5Pclose);
        ArrayOfVector values;
        values << text(name);
        values << (type.valid() ? datatypeInfo(type.get(), "", noValue()) : noValue());
        values << (space.valid() ? dataspaceInfo(space.get()) : noValue());
        if (propertyList.valid() && type.valid() && space.valid()) {
            values << chunkSizeInfo(propertyList.get(), space.get());
            values << fillValueInfo(propertyList.get(), type.get());
            values << filtersInfo(propertyList.get());
        } else {
            values << noValue();
            values << noValue();
            values << noValue();
        }
        values << attributesInfo(dataset);
        return values;
    }
    //=============================================================================
    // Target of a soft link, or file and object of an external link.
    std::vector<std::string>
    linkTarget(hid_t group, const std::string& name, H5L_type_t type, size_t valueSize)
    {
        std::vector<std::string> target;
        std::vector<char> buffer(valueSize + 1, '\0');
        if (H5Lget_val(group, name.c_str(), buffer.data(), buffer.size(), H5P_DEFAULT) < 0) {
            return target;
        }
        if (type == H5L_TYPE_SOFT) {
            target.emplace_back(buffer.data());
        } else if (type == H5L_TYPE_EXTERNAL) {
            const char* externalFile = nullptr;
            const char* externalObject = nullptr;
            if (H5Lunpack_elink_val(
                    buffer.data(), valueSize, nullptr, &externalFile, &externalObject)
                >= 0) {
                target.emplace_back(externalFile != nullptr ? externalFile : "");
                target.emplace_back(externalObject != nullptr ? externalObject : "");
            }
        }
        return target;
    }
    //=============================================================================
    ArrayOfVector
    linkValues(
        const std::string& name, const std::string& type, const std::vector<std::string>& target)
    {
        ArrayOfVector values;
        values << text(name);
        values << text(type);
        values << cellOfText(target);
        return values;
    }
    //=============================================================================
    ArrayOfVector
    groupValues(hid_t group, const std::string& path, VisitedObjects& visited)
    {
        StructArrayBuilder groups(GROUP_FIELDS);
        StructArrayBuilder datasets(DATASET_FIELDS);
        StructArrayBuilder datatypes(DATATYPE_FIELDS);
        StructArrayBuilder links(LINK_FIELDS);
        for (const std::string& name : linkNames(group)) {
            H5L_type_t linkType = H5L_TYPE_ERROR;
            size_t valueSize = 0;
            if (!linkDetails(group, name, linkType, valueSize)) {
                continue;
            }
            if (linkType == H5L_TYPE_SOFT) {
                links.add(
                    linkValues(name, "soft link", linkTarget(group, name, linkType, valueSize)));
                continue;
            }
            if (linkType == H5L_TYPE_EXTERNAL) {
                links.add(linkValues(
                    name, "external link", linkTarget(group, name, linkType, valueSize)));
                continue;
            }
            if (linkType != H5L_TYPE_HARD) {
                links.add(linkValues(name, "user-defined link", {}));
                continue;
            }
            H5O_info_t info;
            if (!objectInfoByName(group, name, info)) {
                continue;
            }
            std::string childPath = joinPath(path, name);
            std::string key = objectKey(info);
            auto found = visited.find(key);
            if (found != visited.end()) {
                links.add(linkValues(name, "hard link", { found->second }));
                continue;
            }
            visited.emplace(key, childPath);
            H5Handle child(H5Oopen(group, name.c_str(), H5P_DEFAULT), H5Oclose);
            if (!child.valid()) {
                continue;
            }
            switch (info.type) {
            case H5O_TYPE_GROUP:
                groups.add(groupValues(child.get(), childPath, visited));
                break;
            case H5O_TYPE_DATASET:
                datasets.add(datasetValues(child.get(), name));
                break;
            case H5O_TYPE_NAMED_DATATYPE:
                datatypes.add(datatypeValues(child.get(), name, attributesInfo(child.get())));
                break;
            default:
                break;
            }
        }
        ArrayOfVector values;
        values << text(path);
        values << groups.build();
        values << datasets.build();
        values << datatypes.build();
        values << links.build();
        values << attributesInfo(group);
        return values;
    }
    //=============================================================================
    // Scalar struct of the object the information was asked for: the fields of
    // its kind, after the name of the file.
    ArrayOf
    withFilename(const std::wstring& fullFilename, const stringVector& fieldNames,
        const ArrayOfVector& values)
    {
        stringVector names;
        names.reserve(fieldNames.size() + 1);
        names.push_back("Filename");
        names.insert(names.end(), fieldNames.begin(), fieldNames.end());
        ArrayOfVector allValues;
        allValues << ArrayOf::characterArray(fullFilename);
        for (size_t k = 0; k < fieldNames.size(); ++k) {
            allValues << values[k];
        }
        return ArrayOf::structScalar(names, allValues);
    }
    //=============================================================================
} // namespace
//=============================================================================
ArrayOf
h5Info(const std::wstring& filename, const std::wstring& location)
{
    std::string h5Location = normalizeLocation(location);
    std::wstring fullFilename;
    H5Handle file(openValidHdf5File(filename, fullFilename), H5Fclose);
    H5Handle object(H5Oopen(file.get(), h5Location.c_str(), H5P_DEFAULT), H5Oclose);
    H5O_info_t info;
    if (!object.valid() || !objectInfo(object.get(), info)) {
        Error(L"Nelson:hdf5:locationNotOpened",
            L"Specified HDF5 object location could not be opened.");
    }
    switch (info.type) {
    case H5O_TYPE_GROUP: {
        VisitedObjects visited;
        visited.emplace(objectKey(info), h5Location);
        return withFilename(
            fullFilename, GROUP_FIELDS, groupValues(object.get(), h5Location, visited));
    }
    case H5O_TYPE_DATASET:
        return withFilename(fullFilename, DATASET_FIELDS,
            datasetValues(object.get(), lastPathComponent(h5Location)));
    case H5O_TYPE_NAMED_DATATYPE:
        return withFilename(fullFilename, DATATYPE_FIELDS,
            datatypeValues(
                object.get(), lastPathComponent(h5Location), attributesInfo(object.get())));
    default:
        Error(L"Nelson:hdf5:locationNotOpened",
            L"Specified HDF5 object location could not be opened.");
    }
    return {};
}
//=============================================================================
} // namespace Nelson
//=============================================================================
