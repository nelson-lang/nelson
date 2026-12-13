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
freqs([1 2], [1 3 2]);
asserts.isequal(numel(f.Children), 2);
axesList = f.Children;
for k = 1:2
  asserts.isequal(axesList(k).Type, 'axes');
  asserts.isequal(axesList(k).XScale, 'log');
  asserts.isequal(numel(axesList(k).Children), 1);
  asserts.isequal(numel(axesList(k).Children(1).XData), 200);
end
close(f);
%=============================================================================
f = figure('Visible', 'off');
freqs([1 2], [1 3 2], logspace(-1, 1, 30));
asserts.isequal(numel(f.Children), 2);
axesList = f.Children;
asserts.isequal(numel(axesList(1).Children(1).XData), 30);
close(f);
%=============================================================================
