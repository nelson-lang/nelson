%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% <--WEIGHT 4-->
a = nfilename();
asserts.isequal(a, 'test_nfilename');
%=============================================================================
p = path();
addpath([nelsonroot(), '/modules/core/tests/']);
a = nfilename();
asserts.isequal(a, 'test_nfilename');
%=============================================================================
run('nfilename1.m');
a = nfilename();
asserts.isequal(a, 'test_nfilename');
%=============================================================================
path(p);
%=============================================================================
% the full path uses the separator returned by filesep
name = mfilename('fullpath');
positions = strfind(name, filesep());
asserts.isfalse(isempty(positions));
asserts.isequal(name(positions(end) + 1:end), 'test_nfilename');
asserts.isequal(name(1:positions(end) - 1), fileparts(name));
asserts.isequal(mfilename('fullpathext'), [name, '.m']);
asserts.isequal(nfilename('fullpath'), name);
if ispc()
  asserts.isfalse(contains(name, '/'));
end
%=============================================================================
