%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
h5_directory = [modulepath('hdf5', 'tests'), '/h5'];
h5_filename = [h5_directory, '/', 'example.h5'];
asserts.istrue(isbuiltin('h5info'));
asserts.isequal(nargout('h5info'), 1);
asserts.isequal(nargin('h5info'), 4);
%=============================================================================
GROUP_FIELDS = {'Name'; 'Groups'; 'Datasets'; 'Datatypes'; 'Links'; 'Attributes'};
DATASET_FIELDS = {'Name'; 'Datatype'; 'Dataspace'; 'ChunkSize'; 'FillValue'; 'Filters'; 'Attributes'};
DATATYPE_FIELDS = {'Name'; 'Class'; 'Type'; 'Size'; 'Attributes'};
DATASPACE_FIELDS = {'Size'; 'MaxSize'; 'Type'};
ATTRIBUTE_FIELDS = {'Name'; 'Datatype'; 'Dataspace'; 'Value'};
%=============================================================================
% whole file
info = h5info(h5_filename);
asserts.istrue(isstruct(info));
asserts.isequal(size(info), [1 1]);
asserts.isequal(fieldnames(info), [{'Filename'}; GROUP_FIELDS]);
asserts.istrue(isfile(info.Filename));
asserts.istrue(endsWith(info.Filename, 'example.h5'));
asserts.isequal(info.Name, '/');
asserts.isequal(info.Datasets, []);
asserts.isequal(info.Datatypes, []);
asserts.isequal(info.Links, []);
%=============================================================================
% groups
asserts.isequal(size(info.Groups), [2 1]);
asserts.isequal(fieldnames(info.Groups), GROUP_FIELDS);
asserts.isequal({info.Groups.Name}, {'/data', '/data_descr'});
asserts.isequal(info.Groups(1).Groups, []);
asserts.isequal(info.Groups(1).Attributes, []);
asserts.isequal(size(info.Groups(1).Datasets), [2 1]);
asserts.isequal({info.Groups(1).Datasets.Name}, {'data', 'label'});
asserts.isequal({info.Groups(2).Datasets.Name}, {'names', 'ordering'});
%=============================================================================
% attributes
asserts.isequal(size(info.Attributes), [3 1]);
asserts.isequal(fieldnames(info.Attributes), ATTRIBUTE_FIELDS);
asserts.isequal({info.Attributes.Name}, {'comment', 'mldata', 'name'});
for k = 1:3
  asserts.isequal(info.Attributes(k).Value, h5readatt(h5_filename, '/', info.Attributes(k).Name));
end
asserts.isequal(info.Attributes(1).Value, 'LibSVM');
asserts.isequal(fieldnames(info.Attributes(1).Datatype), DATATYPE_FIELDS);
asserts.isequal(info.Attributes(1).Datatype.Class, 'H5T_STRING');
asserts.isequal(info.Attributes(1).Datatype.Type.Length, 6);
asserts.isequal(info.Attributes(1).Datatype.Type.Padding, 'H5T_STR_NULLPAD');
asserts.isequal(info.Attributes(1).Datatype.Size, 6);
asserts.isequal(info.Attributes(1).Dataspace.Type, 'scalar');
%=============================================================================
% datasets
d = info.Groups(1).Datasets(1);
asserts.isequal(fieldnames(d), DATASET_FIELDS);
asserts.isequal(d.Name, 'data');
REF = struct('Name', '', 'Class', 'H5T_FLOAT', 'Type', 'H5T_IEEE_F64LE', 'Size', 8, 'Attributes', []);
asserts.isequal(d.Datatype, REF);
asserts.isequal(fieldnames(d.Dataspace), DATASPACE_FIELDS);
REF = struct('Size', [270 13], 'MaxSize', [270 13], 'Type', 'simple');
asserts.isequal(d.Dataspace, REF);
asserts.isequal(d.Dataspace.Size, size(h5read(h5_filename, '/data/data')));
asserts.isequal(d.ChunkSize, []);
asserts.isequal(d.FillValue, 0);
asserts.isequal(d.Filters, []);
asserts.isequal(d.Attributes, []);
%=============================================================================
% variable-length strings
t = info.Groups(2).Datasets(1).Datatype;
asserts.isequal(t.Class, 'H5T_STRING');
REF = struct('Length', 'H5T_VARIABLE', 'Padding', 'H5T_STR_NULLTERM', ...
  'CharacterSet', 'H5T_CSET_ASCII', 'CharacterType', 'H5T_C_S1');
asserts.isequal(t.Type, REF);
asserts.isequal(info.Groups(2).Datasets(1).Dataspace.Size, 2);
asserts.isequal(info.Groups(2).Datasets(1).FillValue, '');
%=============================================================================
% location: a group, a dataset
g = h5info(h5_filename, '/data');
asserts.isequal(fieldnames(g), [{'Filename'}; GROUP_FIELDS]);
asserts.isequal(g.Filename, info.Filename);
asserts.isequal(rmfield(g, 'Filename'), info.Groups(1));
asserts.isequal(h5info(h5_filename, '/data/'), g);
asserts.isequal(h5info(h5_filename, '/'), info);
d = h5info(h5_filename, '/data/label');
asserts.isequal(fieldnames(d), [{'Filename'}; DATASET_FIELDS]);
asserts.isequal(d.Name, 'label');
asserts.isequal(rmfield(d, 'Filename'), info.Groups(1).Datasets(2));
%=============================================================================
% text encoding option
asserts.isequal(h5info(h5_filename, 'TextEncoding', 'UTF-8'), info);
asserts.isequal(h5info(h5_filename, 'TextEncoding', 'system'), info);
asserts.isequal(h5info(h5_filename, '/data', 'TextEncoding', 'UTF-8'), g);
asserts.isequal(h5info(h5_filename, '/data', 'textencoding', 'utf-8'), g);
%=============================================================================
% file created with chunking, filters, fill value and attributes
filename = [tempdir(), 'test_h5info.h5'];
if isfile(filename)
  rmfile(filename);
end
h5create(filename, '/g1/d1', [10 20], 'ChunkSize', [5 5], 'Deflate', 9, 'Shuffle', true, ...
  'Fletcher32', true, 'FillValue', int32(3), 'Datatype', 'int32');
h5create(filename, '/g1/d2', [Inf 4], 'ChunkSize', [4 4]);
h5create(filename, '/g2/v', [1 3], 'Datatype', 'single');
h5write(filename, '/g2/v', single([1 2 3]));
h5writeatt(filename, '/g1/d1', 'unit', 'meter');
h5writeatt(filename, '/', 'version', 3);
h5writeatt(filename, '/g1', 'vec', int16([1 2 3; 4 5 6]));
info = h5info(filename);
asserts.isequal({info.Groups.Name}, {'/g1', '/g2'});
asserts.isequal(info.Attributes.Name, 'version');
asserts.isequal(info.Attributes.Value, 3);
asserts.isequal(info.Attributes.Datatype.Type, 'H5T_IEEE_F64LE');
asserts.isequal(info.Groups(1).Attributes.Name, 'vec');
asserts.isequal(info.Groups(1).Attributes.Value, int16([1 2 3; 4 5 6]));
asserts.isequal(info.Groups(1).Attributes.Datatype.Class, 'H5T_INTEGER');
asserts.isequal(info.Groups(1).Attributes.Datatype.Type, 'H5T_STD_I16LE');
asserts.isequal(info.Groups(1).Attributes.Datatype.Size, 2);
asserts.isequal(info.Groups(1).Attributes.Dataspace.Size, [2 3]);
d = info.Groups(1).Datasets(1);
asserts.isequal(d.Name, 'd1');
asserts.isequal(d.Datatype.Type, 'H5T_STD_I32LE');
asserts.isequal(d.Datatype.Size, 4);
asserts.isequal(d.Dataspace.Size, [10 20]);
asserts.isequal(d.Dataspace.MaxSize, [10 20]);
asserts.isequal(d.Dataspace.Size, size(h5read(filename, '/g1/d1')));
asserts.isequal(d.ChunkSize, [5 5]);
asserts.isequal(d.FillValue, int32(3));
asserts.isequal(class(d.FillValue), 'int32');
asserts.isequal(size(d.Filters), [3 1]);
asserts.isequal(fieldnames(d.Filters), {'Name'; 'Data'});
asserts.isequal(sort({d.Filters.Name}), {'deflate', 'fletcher32', 'shuffle'});
deflate = d.Filters(strcmp({d.Filters.Name}, 'deflate'));
asserts.isequal(deflate.Data, 9);
asserts.isequal(d.Attributes.Name, 'unit');
asserts.isequal(d.Attributes.Value, 'meter');
asserts.isequal(d.Attributes.Dataspace, struct('Size', 1, 'MaxSize', 1, 'Type', 'scalar'));
d = info.Groups(1).Datasets(2);
asserts.isequal(d.Name, 'd2');
asserts.isequal(d.Dataspace.Size, [0 4]);
asserts.isequal(d.Dataspace.MaxSize, [Inf 4]);
asserts.isequal(d.ChunkSize, [4 4]);
asserts.isequal(d.Filters, []);
asserts.isequal(d.FillValue, 0);
d = info.Groups(2).Datasets;
asserts.isequal(d.Name, 'v');
asserts.isequal(d.Datatype.Type, 'H5T_IEEE_F32LE');
asserts.isequal(d.FillValue, single(0));
asserts.isequal(d.ChunkSize, []);
d = h5info(filename, '/g1/d1');
asserts.isequal(rmfield(d, 'Filename'), info.Groups(1).Datasets(1));
rmfile(filename);
%=============================================================================
% datatype classes
info = h5info([h5_directory, '/h5ex_t_cmpd.h5']);
t = info.Datasets.Datatype;
asserts.isequal(t.Class, 'H5T_COMPOUND');
asserts.isequal(fieldnames(t.Type), {'Member'});
asserts.isequal(size(t.Type.Member), [4 1]);
asserts.isequal(fieldnames(t.Type.Member), {'Name'; 'Datatype'});
asserts.isequal({t.Type.Member.Name}, {'serial_no', 'location', 'temperature', 'pressure'});
asserts.isequal(t.Type.Member(1).Datatype.Type, 'H5T_STD_I32LE');
asserts.isequal(t.Type.Member(2).Datatype.Class, 'H5T_STRING');
asserts.isequal(t.Type.Member(3).Datatype.Type, 'H5T_IEEE_F64LE');
asserts.isequal(info.Datasets.FillValue, []);
%=============================================================================
info = h5info([h5_directory, '/h5ex_t_enum.h5']);
t = info.Datasets.Datatype;
asserts.isequal(t.Class, 'H5T_ENUM');
asserts.isequal(fieldnames(t.Type), {'Type'; 'Member'});
asserts.isequal(t.Type.Type, 'H5T_STD_I32LE');
asserts.isequal({t.Type.Member.Name}, {'SOLID', 'LIQUID', 'GAS', 'PLASMA'});
asserts.isequal([t.Type.Member.Value], [1 2 3 4]);
asserts.isequal(info.Datasets.Dataspace.Size, [4 7]);
%=============================================================================
info = h5info([h5_directory, '/h5ex_t_array.h5']);
t = info.Datasets.Datatype;
asserts.isequal(t.Class, 'H5T_ARRAY');
asserts.isequal(fieldnames(t.Type), {'Datatype'; 'Dimensions'});
asserts.isequal(t.Type.Dimensions, [3 5]);
asserts.isequal(t.Type.Datatype.Type, 'H5T_STD_I64LE');
asserts.isequal(t.Size, 120);
%=============================================================================
info = h5info([h5_directory, '/h5ex_t_vlen.h5']);
t = info.Datasets.Datatype;
asserts.isequal(t.Class, 'H5T_VLEN');
asserts.isequal(fieldnames(t.Type), DATATYPE_FIELDS);
asserts.isequal(t.Type.Type, 'H5T_STD_I32LE');
%=============================================================================
info = h5info([h5_directory, '/h5ex_t_opaque.h5']);
asserts.isequal(info.Datasets.Datatype.Class, 'H5T_OPAQUE');
asserts.isequal(info.Datasets.Datatype.Type, 'Character array');
asserts.isequal(info.Datasets.Datatype.Size, 7);
%=============================================================================
info = h5info([h5_directory, '/h5ex_t_bit.h5']);
asserts.isequal(info.Datasets.Datatype.Class, 'H5T_BITFIELD');
asserts.isequal(info.Datasets.Datatype.Type, 'H5T_STD_B8BE');
%=============================================================================
info = h5info([h5_directory, '/h5ex_t_int.h5']);
asserts.isequal(info.Datasets.Datatype.Type, 'H5T_STD_I64BE');
asserts.isequal(info.Datasets.FillValue, int64(0));
%=============================================================================
info = h5info([h5_directory, '/h5ex_t_regref.h5']);
asserts.isequal({info.Datasets.Name}, {'DS1', 'DS2'});
asserts.isequal(info.Datasets(1).Datatype.Class, 'H5T_REFERENCE');
asserts.isequal(info.Datasets(1).Datatype.Type, 'H5T_STD_REF_DSETREG');
asserts.isequal(info.Datasets(2).Datatype.Type, 'H5T_STD_I8LE');
%=============================================================================
info = h5info([h5_directory, '/h5ex_t_string.h5']);
t = info.Datasets.Datatype;
asserts.isequal(t.Type.Length, 7);
asserts.isequal(t.Type.Padding, 'H5T_STR_SPACEPAD');
asserts.isequal(t.Size, 7);
%=============================================================================
% named datatype
info = h5info([h5_directory, '/h5ex_t_commit.h5']);
asserts.isequal(info.Datasets, []);
asserts.isequal(fieldnames(info.Datatypes), DATATYPE_FIELDS);
asserts.isequal(info.Datatypes.Name, 'Sensor_Type');
asserts.isequal(info.Datatypes.Class, 'H5T_COMPOUND');
asserts.isequal(info.Datatypes.Size, 28);
t = h5info([h5_directory, '/h5ex_t_commit.h5'], '/Sensor_Type');
asserts.isequal(fieldnames(t), [{'Filename'}; DATATYPE_FIELDS]);
asserts.isequal(rmfield(t, 'Filename'), info.Datatypes);
%=============================================================================
% attributes of every class
names = {'array', 'bit', 'cmpd', 'enum', 'float', 'int', 'opaque', 'regref', 'string', 'vlen', 'vlstring'};
for k = 1:numel(names)
  filename = [h5_directory, '/h5ex_t_', names{k}, 'att.h5'];
  info = h5info(filename);
  for d = 1:numel(info.Datasets)
    attributes = info.Datasets(d).Attributes;
    for a = 1:numel(attributes)
      location = ['/', info.Datasets(d).Name];
      asserts.isequal(attributes(a).Value, h5readatt(filename, location, attributes(a).Name));
    end
  end
end
info = h5info([h5_directory, '/h5ex_t_floatatt.h5']);
asserts.isequal({info.Datasets.Attributes.Name}, {'A1', 'A2', 'A3', 'A5', 'A6'});
asserts.isequal(info.Datasets.Attributes(1).Dataspace.Size, [4 7]);
asserts.isequal(info.Datasets.Attributes(3).Dataspace, struct('Size', 0, 'MaxSize', 0, 'Type', 'null'));
asserts.isequal(info.Datasets.Dataspace, struct('Size', 1, 'MaxSize', 1, 'Type', 'scalar'));
%=============================================================================
% soft, external and extra hard links (the file holds a cycle of groups)
info = h5info([h5_directory, '/h5info_links.h5']);
asserts.isequal(size(info.Links), [2 1]);
asserts.isequal(fieldnames(info.Links), {'Name'; 'Type'; 'Value'});
asserts.isequal(info.Links(1), struct('Name', 'external', 'Type', 'external link', ...
  'Value', {{'other_file.h5', '/target/object'}}));
asserts.isequal(info.Links(2), struct('Name', 'soft_to_d1', 'Type', 'soft link', 'Value', {{'/g1/d1'}}));
asserts.isequal({info.Groups.Name}, {'/g1', '/g2'});
asserts.isequal(info.Groups(1).Datasets.Name, 'd1');
asserts.isequal(info.Groups(2).Datasets, []);
asserts.isequal({info.Groups(2).Links.Name}, {'alias_of_d1', 'dangling'});
asserts.isequal({info.Groups(2).Links.Type}, {'hard link', 'soft link'});
asserts.isequal(info.Groups(2).Links(1).Value, {'/g1/d1'});
asserts.isequal(info.Groups(2).Links(2).Value, {'/nowhere'});
asserts.isequal(info.Groups(2).Groups.Name, '/g2/sub');
asserts.isequal(info.Groups(2).Groups.Links, struct('Name', 'back_to_root', 'Type', 'hard link', 'Value', {{'/'}}));
%=============================================================================
% errors
asserts.checkerror('h5info()', _('Not enough input arguments.'));
asserts.checkerror('h5info(h5_filename, ''/'', ''TextEncoding'', ''UTF-8'', 1)', _('Too many input arguments.'));
asserts.checkerror('h5info(h5_filename, ''data'')', _('Second argument must start with ''/''.'), ...
  'Nelson:hdf5:invalidLocationPath');
asserts.checkerror('h5info(h5_filename, ''/not_here'')', _('Specified HDF5 object location could not be opened.'));
asserts.checkerror('h5info([tempdir(), ''not_a_file_h5info.h5''])', _('File does not exist.'));
asserts.checkerror('h5info([modulepath(''hdf5'', ''tests''), ''/test_h5info.m''])', _('HDF5 format file expected.'));
asserts.checkerror('h5info(h5_filename, ''TextEncoding'', ''latin1'')', _('''TextEncoding'' must be ''system'' or ''UTF-8''.'));
asserts.checkerror('h5info(h5_filename, ''Encoding'', ''UTF-8'')', _('''TextEncoding'' option expected.'));
%=============================================================================
