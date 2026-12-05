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
% The shipped examples run headless from their saved control values.
previousVisible = get(groot, 'DefaultFigureVisible');
set(groot, 'DefaultFigureVisible', 'off');
examples = {'notebook_showcase', 'interactive_signals', 'notebook_controls'};
for k = 1:numel(examples)
  notebook([modulepath('notebook'), '/examples/', examples{k}, '.nlx']);
  close('all');
end
set(groot, 'DefaultFigureVisible', previousVisible);
asserts.isequal(frequency, 3);
asserts.isequal(shape, "sine");
asserts.isequal(zeta, 0.15);
asserts.isequal(lineColor, [0.851 0.325 0.098]);
asserts.isequal(dataFile, "");
asserts.isequal(data, chirpSignal);
%=============================================================================
