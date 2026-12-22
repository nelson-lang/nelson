%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% a package function calls the global function of the same name by its bare name
folder = [tempname(), '/'];
mkdir([folder, '+ownnamepkg']);
filewrite([folder, '+ownnamepkg/numel.m'], ["function r = numel(x, k)"; "  r = -1;"; "  if nargin == 2"; "    r = numel(x);"; "  end"; "end"]);
filewrite([folder, '+ownnamepkg/countdown.m'], ["function r = countdown(n)"; "  r = n;"; "  if n > 0"; "    r = ownnamepkg.countdown(n - 1);"; "  end"; "end"]);
addpath(folder);
asserts.isequal(ownnamepkg.numel([1 2 3], 1), 3);
asserts.isequal(ownnamepkg.countdown(3), 0);
rmpath(folder);
%=============================================================================
