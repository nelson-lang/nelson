%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% <--ADV-CLI MODE-->
%=============================================================================
f = figure('Visible', 'off');
pade(0.1, 3);
asserts.isequal(numel(findobj(f, 'Type', 'axes')), 2);
asserts.isequal(numel(findobj(f, 'Type', 'line')), 4);
close(f);
%=============================================================================
f = figure('Visible', 'off');
pade(0, 2);
asserts.isequal(numel(findobj(f, 'Type', 'axes')), 2);
close(f);
%=============================================================================
