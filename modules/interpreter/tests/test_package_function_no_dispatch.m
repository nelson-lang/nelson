%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% <--REUSE PROCESS-->
directory = tempname();
mkdir(directory);
cleanup = onCleanup(@() rmdir(directory, 's'));
previousPath = path();
restore = onCleanup(@() path(previousPath));
mkdir(fullfile(directory, '+nd_probe_pkg'));
filewrite(fullfile(directory, 'NdProbeClass.m'), {'classdef NdProbeClass', 'methods', ...
  'function r = whoRuns(obj)', 'r = ''method'';', 'end', 'end', 'end'});
filewrite(fullfile(directory, '+nd_probe_pkg', 'whoRuns.m'), ...
  {'function r = whoRuns(obj)', 'r = ''package'';', 'end'});
addpath(directory);
obj = NdProbeClass();
%=============================================================================
% The qualified name reaches the package function, never the method of the same name.
asserts.isequal(nd_probe_pkg.whoRuns(obj), 'package');
asserts.isequal(feval('nd_probe_pkg.whoRuns', obj), 'package');
handle = @nd_probe_pkg.whoRuns;
asserts.isequal(handle(obj), 'package');
asserts.isequal(whoRuns(obj), 'method');
%=============================================================================
