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
asserts.istrue(ismacro('h5disp'));
asserts.isequal(nargout('h5disp'), 0);
%=============================================================================
% whole file, default mode
txt = evalc('h5disp(h5_filename)');
lines = strtrim(strsplit(txt, newline));
lines = lines(~cellfun(@isempty, lines));
asserts.isequal(lines{1}, 'HDF5 example.h5');
asserts.isequal(lines{2}, 'Group ''/''');
asserts.istrue(any(strcmp(lines, 'Attributes:')));
asserts.istrue(any(strcmp(lines, '''comment'':  ''LibSVM''')));
asserts.istrue(any(strcmp(lines, 'Group ''/data''')));
asserts.istrue(any(strcmp(lines, 'Group ''/data_descr''')));
asserts.istrue(any(strcmp(lines, 'Dataset ''data''')));
asserts.istrue(any(strcmp(lines, 'Dataset ''label''')));
asserts.istrue(any(strcmp(lines, 'Dataset ''names''')));
asserts.istrue(any(strcmp(lines, 'Dataset ''ordering''')));
asserts.istrue(any(strcmp(lines, 'Size:  270x13')));
asserts.istrue(any(strcmp(lines, 'MaxSize:  270x13')));
asserts.istrue(any(strcmp(lines, 'Datatype:   H5T_IEEE_F64LE (double)')));
asserts.istrue(any(strcmp(lines, 'ChunkSize:  []')));
asserts.istrue(any(strcmp(lines, 'Filters:  none')));
asserts.istrue(any(strcmp(lines, 'FillValue:  0')));
asserts.istrue(any(strcmp(lines, 'String Length: variable')));
%=============================================================================
% 'simple' is the default mode
asserts.isequal(evalc('h5disp(h5_filename, ''/'', ''simple'')'), txt);
asserts.isequal(evalc('h5disp(h5_filename, ''/'')'), txt);
asserts.isequal(evalc('h5disp(h5_filename, ''/'', ''SIMPLE'')'), txt);
asserts.isequal(evalc('h5disp(h5_filename, ''TextEncoding'', ''UTF-8'')'), txt);
asserts.isequal(evalc('h5disp(h5_filename, ''/'', ''simple'', ''TextEncoding'', ''system'')'), txt);
%=============================================================================
% 'min' mode: names of groups and datasets only
txt = evalc('h5disp(h5_filename, ''/'', ''min'')');
lines = strtrim(strsplit(txt, newline));
lines = lines(~cellfun(@isempty, lines));
REF = {'HDF5 example.h5', 'Group ''/''', 'Group ''/data''', 'Dataset ''data''', 'Dataset ''label''', ...
  'Group ''/data_descr''', 'Dataset ''names''', 'Dataset ''ordering'''};
asserts.isequal(lines, REF);
%=============================================================================
% location: a group
txt = evalc('h5disp(h5_filename, ''/data_descr'', ''min'')');
lines = strtrim(strsplit(txt, newline));
lines = lines(~cellfun(@isempty, lines));
REF = {'HDF5 example.h5', 'Group ''/data_descr''', 'Dataset ''names''', 'Dataset ''ordering'''};
asserts.isequal(lines, REF);
%=============================================================================
% location: a dataset
txt = evalc('h5disp(h5_filename, ''/data/label'')');
lines = strtrim(strsplit(txt, newline));
lines = lines(~cellfun(@isempty, lines));
REF = {'HDF5 example.h5', 'Dataset ''label''', 'Size:  1x270', 'MaxSize:  1x270', ...
  'Datatype:   H5T_IEEE_F64LE (double)', 'ChunkSize:  []', 'Filters:  none', 'FillValue:  0'};
asserts.isequal(lines, REF);
txt = evalc('h5disp(h5_filename, ''/data/label'', ''min'')');
lines = strtrim(strsplit(txt, newline));
lines = lines(~cellfun(@isempty, lines));
asserts.isequal(lines, {'HDF5 example.h5', 'Dataset ''label'''});
%=============================================================================
% string arguments
asserts.isequal(evalc('h5disp(string(h5_filename), "/data/label", "min")'), txt);
%=============================================================================
% chunking, filters, fill value, unlimited dimension, attributes
filename = [tempdir(), 'test_h5disp.h5'];
if isfile(filename)
  rmfile(filename);
end
h5create(filename, '/g1/d1', [10 20], 'ChunkSize', [5 5], 'Deflate', 9, 'Shuffle', true, ...
  'Fletcher32', true, 'FillValue', int32(3), 'Datatype', 'int32');
h5create(filename, '/g1/d2', [Inf 4], 'ChunkSize', [4 4]);
h5writeatt(filename, '/g1/d1', 'unit', 'meter');
h5writeatt(filename, '/', 'version', 3);
h5writeatt(filename, '/g1', 'vec', int16([1 2 3; 4 5 6]));
h5writeatt(filename, '/g1', 'row', [1.5 2 3]);
txt = evalc('h5disp(filename)');
lines = strtrim(strsplit(txt, newline));
lines = lines(~cellfun(@isempty, lines));
asserts.isequal(lines{1}, 'HDF5 test_h5disp.h5');
asserts.istrue(any(strcmp(lines, '''version'':  3')));
asserts.istrue(any(strcmp(lines, '''vec'':  2x3 H5T_INTEGER')));
asserts.istrue(any(strcmp(lines, '''row'':  1.5 2 3')));
asserts.istrue(any(strcmp(lines, '''unit'':  ''meter''')));
asserts.istrue(any(strcmp(lines, 'Size:  10x20')));
asserts.istrue(any(strcmp(lines, 'Datatype:   H5T_STD_I32LE (int32)')));
asserts.istrue(any(strcmp(lines, 'ChunkSize:  5x5')));
asserts.istrue(any(strcmp(lines, 'Filters:  shuffle, deflate(9), fletcher32')));
asserts.istrue(any(strcmp(lines, 'FillValue:  3')));
asserts.istrue(any(strcmp(lines, 'Size:  0x4')));
asserts.istrue(any(strcmp(lines, 'MaxSize:  Infx4')));
asserts.istrue(any(strcmp(lines, 'ChunkSize:  4x4')));
rmfile(filename);
%=============================================================================
% datatype classes
txt = evalc('h5disp([h5_directory, ''/h5ex_t_cmpd.h5''])');
lines = strtrim(strsplit(txt, newline));
asserts.istrue(any(strcmp(lines, 'Datatype:   H5T_COMPOUND')));
asserts.istrue(any(strcmp(lines, 'Member ''serial_no'': H5T_STD_I32LE (int32)')));
asserts.istrue(any(strcmp(lines, 'Member ''location'': H5T_STRING')));
asserts.istrue(any(strcmp(lines, 'Member ''pressure'': H5T_IEEE_F64LE (double)')));
txt = evalc('h5disp([h5_directory, ''/h5ex_t_enum.h5''])');
lines = strtrim(strsplit(txt, newline));
asserts.istrue(any(strcmp(lines, 'Datatype:   H5T_ENUM')));
asserts.istrue(any(strcmp(lines, 'Base Type: H5T_STD_I32LE (int32)')));
asserts.istrue(any(strcmp(lines, 'Member ''PLASMA'': 4')));
txt = evalc('h5disp([h5_directory, ''/h5ex_t_array.h5''])');
lines = strtrim(strsplit(txt, newline));
asserts.istrue(any(strcmp(lines, 'Datatype:   H5T_ARRAY')));
asserts.istrue(any(strcmp(lines, 'Size: 3x5')));
asserts.istrue(any(strcmp(lines, 'Base Type: H5T_STD_I64LE (int64)')));
txt = evalc('h5disp([h5_directory, ''/h5ex_t_vlen.h5''])');
lines = strtrim(strsplit(txt, newline));
asserts.istrue(any(strcmp(lines, 'Datatype:   H5T_VLEN')));
asserts.istrue(any(strcmp(lines, 'Base Type: H5T_STD_I32LE (int32)')));
txt = evalc('h5disp([h5_directory, ''/h5ex_t_opaque.h5''])');
lines = strtrim(strsplit(txt, newline));
asserts.istrue(any(strcmp(lines, 'Datatype:   H5T_OPAQUE')));
asserts.istrue(any(strcmp(lines, 'Tag: Character array')));
txt = evalc('h5disp([h5_directory, ''/h5ex_t_string.h5''])');
lines = strtrim(strsplit(txt, newline));
asserts.istrue(any(strcmp(lines, 'String Length: 7')));
asserts.istrue(any(strcmp(lines, 'Padding: H5T_STR_SPACEPAD')));
asserts.istrue(any(strcmp(lines, 'Character Set: H5T_CSET_ASCII')));
asserts.istrue(any(strcmp(lines, 'Character Type: H5T_C_S1')));
txt = evalc('h5disp([h5_directory, ''/h5ex_t_intatt.h5''])');
lines = strtrim(strsplit(txt, newline));
asserts.istrue(any(strcmp(lines, 'Size:  scalar')));
asserts.istrue(any(strcmp(lines, '''A1'':  4x7 H5T_INTEGER')));
asserts.istrue(any(strcmp(lines, '''A8'':  110')));
txt = evalc('h5disp([h5_directory, ''/h5ex_t_stringatt.h5''])');
lines = strtrim(strsplit(txt, newline));
asserts.istrue(any(strcmp(lines, '''A1'':  ''Parting'', ''is such'', ''sweet  '', ''sorrow.''')));
%=============================================================================
% named datatype
txt = evalc('h5disp([h5_directory, ''/h5ex_t_commit.h5''])');
lines = strtrim(strsplit(txt, newline));
asserts.istrue(any(strcmp(lines, 'Datatype ''Sensor_Type''')));
asserts.istrue(any(strcmp(lines, 'Datatype:   H5T_COMPOUND')));
txt = evalc('h5disp([h5_directory, ''/h5ex_t_commit.h5''], ''/Sensor_Type'', ''min'')');
lines = strtrim(strsplit(txt, newline));
lines = lines(~cellfun(@isempty, lines));
asserts.isequal(lines, {'HDF5 h5ex_t_commit.h5', 'Datatype ''Sensor_Type'''});
%=============================================================================
% links
txt = evalc('h5disp([h5_directory, ''/h5info_links.h5''])');
lines = strtrim(strsplit(txt, newline));
asserts.istrue(any(strcmp(lines, 'External Link ''external'' to file ''other_file.h5'', object ''/target/object''')));
asserts.istrue(any(strcmp(lines, 'Soft Link ''soft_to_d1'' to ''/g1/d1''')));
asserts.istrue(any(strcmp(lines, 'Soft Link ''dangling'' to ''/nowhere''')));
asserts.istrue(any(strcmp(lines, 'Hard Link ''alias_of_d1'' to ''/g1/d1''')));
asserts.istrue(any(strcmp(lines, 'Hard Link ''back_to_root'' to ''/''')));
txt = evalc('h5disp([h5_directory, ''/h5info_links.h5''], ''/'', ''min'')');
asserts.isfalse(contains(txt, 'Link'));
asserts.istrue(contains(txt, 'Dataset ''d1'''));
%=============================================================================
% errors
asserts.checkerror('h5disp()', _('Not enough input arguments.'));
asserts.checkerror('h5disp(h5_filename, ''/'', ''min'', ''simple'')', _('Too many input arguments.'));
asserts.checkerror('h5disp(h5_filename, ''/'', ''full'')', _('Mode must be ''min'' or ''simple''.'), ...
  'Nelson:h5disp:invalidMode');
asserts.checkerror('h5disp(h5_filename, ''/'', 3)', _('Mode must be ''min'' or ''simple''.'));
asserts.checkerror('h5disp(h5_filename, ''data'')', _('Second argument must start with ''/''.'));
asserts.checkerror('h5disp(h5_filename, ''/not_here'')', _('Specified HDF5 object location could not be opened.'));
asserts.checkerror('h5disp([tempdir(), ''not_a_file_h5disp.h5''])', _('File does not exist.'));
asserts.checkerror('h5disp(h5_filename, ''/'', ''min'', ''TextEncoding'', ''latin1'')', ...
  _('''TextEncoding'' must be ''system'' or ''UTF-8''.'));
%=============================================================================
