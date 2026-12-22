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
clipboardImagePath = '';
if strcmp(computer('arch'), 'wasm32')
  clipboardImagePath = getenv('NELSON_TEST_CLIPBOARD_IMAGE');
  if ~isempty(clipboardImagePath) && isfile(clipboardImagePath)
    rmfile(clipboardImagePath);
  end
end
f = figure('Position', [100 100 320 240], 'Color', [1 0 0]);
plot([0 1], [0 1], 'Color', [0 0 1], 'LineWidth', 5);
try
  copygraphics(f);
catch ex
  close(f);
  skip_testsuite(isempty(clipboardImagePath) && strcmp(ex.identifier, 'Nelson:copygraphics:copyFailed'), ...
                 _('Image clipboard unavailable in this test host.'));
  rethrow(ex);
end
close(f);
if ~isempty(clipboardImagePath)
  asserts.istrue(isfile(clipboardImagePath));
  pixels = imread(clipboardImagePath);
  rmfile(clipboardImagePath);
  asserts.isequal(size(pixels), [240 320 3]);
  red = pixels(:, :, 1) > 200 & pixels(:, :, 2) < 40 & pixels(:, :, 3) < 40;
  blue = pixels(:, :, 1) < 40 & pixels(:, :, 2) < 40 & pixels(:, :, 3) > 200;
  asserts.istrue(nnz(red) > 100);
  asserts.istrue(nnz(blue) > 100);
end
%=============================================================================
