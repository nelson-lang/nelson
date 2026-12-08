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
% A block library written for another manifest format is not loaded, and
% NFlow.addlibrarypath says so with a warning.
%=============================================================================
root = [tempname(), '_nflow_libformat'];
mkdir([root, '/oldlib']);
fid = fopen([root, '/oldlib/library.json'], 'wt');
fwrite(fid, ['{"id": "custom.oldformat", "title": "Old", "format": "nflow-1", ', ...
  '"blocks": [{"type": "oldBlock", "label": "Old", "phases": ["OUTPUT"], ', ...
  '"outputs": [{"x": 80, "y": 40}]}]}']);
fclose(fid);
lastwarn('');
NFlow.addlibrarypath(root);
[msg, id] = lastwarn();
assert_isequal(id, 'Nelson:nflow_engine:libraryIgnored');
assert_istrue(contains(msg, 'custom.oldformat'));
assert_istrue(contains(msg, 'nflow-3'));
NFlow.rmlibrarypath(root);
rmdir(root, 's');
%=============================================================================
