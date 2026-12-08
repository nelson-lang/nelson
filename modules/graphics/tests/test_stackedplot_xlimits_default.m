%=============================================================================
% Copyright (c) 2026-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% <--ADV-CLI MODE-->
%=============================================================================
% Without XLimits, a stacked plot reports the extent of its x data.
%=============================================================================
s = stackedplot(figure('Visible', 'off'), magic(4));
assert_isequal(s.XLimits, [1 4]);
s = stackedplot(figure('Visible', 'off'), (1:10)', rand(10, 2));
assert_isequal(s.XLimits, [1 10]);
s.XLimits = [2 3];
drawnow();
assert_isequal(s.XLimits, [2 3]);
axesHandles = findall(s.Children, 'Type', 'axes');
assert_isequal(axesHandles(1).XLim, [2 3]);
s = stackedplot(figure('Visible', 'off'), [1 2 3 4]', [1 2; 3 4; 5 6; 7 8], 'XLimits', [0 5]);
assert_isequal(s.XLimits, [0 5]);
close all
%=============================================================================
