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
% A crossing on an edge between two cells put out of use by NaN corners is a line of one
% point for contourc, and no line of a contour object.
Z = repmat(1:5, 5, 1);
Z([2 4], [2 3]) = NaN;
C = contourc(Z, [2.5 2.5]);
asserts.isequal(C, [2.5 2.5 2.5 2.5 2.5 2.5; 1 3 1 5 1 1]);
f = figure('Visible', 'off');
M = contour(Z, [2.5 2.5]);
asserts.isequal(size(M), [2 0]);
close(f);
%=============================================================================
