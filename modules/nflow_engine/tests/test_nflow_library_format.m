%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% <--ENGLISH IMPOSED-->
%=============================================================================
% A block library written for another manifest format, a manifest that does
% not conform to the nflow-3 library schema, and a manifest that is not JSON
% are not loaded, and NFlow.addlibrarypath says so with a warning. A valid
% library loads without one.
%=============================================================================
function local_write(file, text)
  fid = fopen(file, 'wt');
  fwrite(fid, text);
  fclose(fid);
end
%=============================================================================
function [msg, id] = local_add(root)
  lastwarn('');
  NFlow.addlibrarypath(root);
  [msg, id] = lastwarn();
  NFlow.rmlibrarypath(root);
end
%=============================================================================
root = [tempname(), '_nflow_libformat'];
mkdir([root, '/oldlib']);
local_write([root, '/oldlib/library.json'], ['{"id": "custom.oldformat", "title": "Old", "format": "nflow-1", ', ...
  '"blocks": [{"type": "oldBlock", "label": "Old", "phases": ["OUTPUT"], ', ...
  '"outputs": [{"x": 80, "y": 40}]}]}']);
[msg, id] = local_add(root);
assert_isequal(id, 'Nelson:nflow_engine:libraryIgnored');
assert_istrue(contains(msg, 'custom.oldformat'));
assert_istrue(contains(msg, 'nflow-3'));
rmdir(root, 's');
%=============================================================================
% Not conform to the library schema: the warning names the library, its
% manifest and the first problems.
root = [tempname(), '_nflow_libschema'];
mkdir([root, '/badlib']);
local_write([root, '/badlib/library.json'], ['{"id": "custom.badschema", "format": "nflow-3", ', ...
  '"blocks": [{"type": "badBlock", "label": "Bad", "phases": ["SOMETIMES"], "colour": "red"}]}']);
[msg, id] = local_add(root);
assert_isequal(id, 'Nelson:nflow_engine:libraryIgnored');
assert_istrue(contains(msg, 'custom.badschema'));
assert_istrue(contains(msg, 'is not a valid nflow-3 library manifest'));
assert_istrue(contains(msg, '/blocks/0/phases/0: "SOMETIMES" is not one of'));
assert_istrue(contains(msg, 'unknown key ''colour'''));
rmdir(root, 's');
%=============================================================================
% Not JSON.
root = [tempname(), '_nflow_libjson'];
mkdir([root, '/brokenlib']);
local_write([root, '/brokenlib/library.json'], '{"id": "custom.broken",');
[msg, id] = local_add(root);
assert_isequal(id, 'Nelson:nflow_engine:libraryIgnored');
assert_istrue(contains(msg, 'Invalid library manifest ignored'));
rmdir(root, 's');
%=============================================================================
% A valid library: no warning.
root = [tempname(), '_nflow_libvalid'];
mkdir([root, '/goodlib']);
local_write([root, '/goodlib/library.json'], ['{"id": "custom.good", "title": "Good", "version": "1.0.0", ', ...
  '"format": "nflow-3", "blocks": [{"type": "goodBlock", "label": "Good", "phases": ["OUTPUT"], ', ...
  '"width": 80, "height": 80, "outputs": [{"x": 80, "y": 40, "side": "right"}], ', ...
  '"defaultParams": {"Gain": 1}, "paramSpecs": {"Gain": {"kind": "expression"}}}]}']);
[msg, id] = local_add(root);
assert_isequal(id, '');
rmdir(root, 's');
%=============================================================================
