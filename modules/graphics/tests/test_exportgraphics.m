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
% Sizes in pixels the reference writes for the same figures: glyphs land up to two pixels
% apart at 96 dpi, a few more at higher resolutions. The padding is in pixels of the picture.
d = tempname();
mkdir(d);
f = figure('Visible', 'off', 'Position', [100 100 560 420]);
ax = axes(f);
plot(ax, 1:10);
title(ax, 'Title');
xlabel(ax, 'X');
ylabel(ax, 'Y');
cases = {
  'ax_r96.png', {ax, 'Resolution', 96}, [484 399], 2
  'fig_r96.png', {f, 'Resolution', 96}, [484 399], 2
  'ax_pad0.png', {ax, 'Resolution', 96, 'Padding', 0}, [480 395], 2
  'ax_pad20.png', {ax, 'Resolution', 96, 'Padding', 20}, [520 435], 2
  'ax_padfig.png', {ax, 'Resolution', 96, 'Padding', 'figure'}, [560 420], 1
  'ax_tight.png', {ax, 'Resolution', 96, 'Padding', 'tight'}, [484 399], 2
  'ax_default.png', {ax}, [755 619], 4
  'ax_r300.png', {ax, 'Resolution', 300}, [1502 1230], 4
  'ax_r300_pad20.png', {ax, 'Resolution', 300, 'Padding', 20}, [1538 1266], 4
  'ax_r72_pad10.png', {ax, 'Resolution', 72, 'Padding', 10}, [381 315], 2
  };
for k = 1:size(cases, 1)
  filename = fullfile(d, cases{k, 1});
  a = cases{k, 2};
  exportgraphics(a{1}, filename, a{2:end});
  im = imread(filename);
  assert_isapprox([size(im, 2), size(im, 1)], cases{k, 3}, 0, cases{k, 4});
end
%=============================================================================
% background and color space
filename = fullfile(d, 'red.png');
exportgraphics(ax, filename, 'Resolution', 96, 'BackgroundColor', 'r');
im = imread(filename);
assert_isequal(double(squeeze(im(1, 1, :)))', [255 0 0]);
filename = fullfile(d, 'none.png');
exportgraphics(ax, filename, 'Resolution', 96, 'BackgroundColor', 'none');
im = imread(filename);
assert_isequal(double(squeeze(im(1, 1, :)))', [255 255 255]);
filename = fullfile(d, 'gray.png');
exportgraphics(ax, filename, 'Resolution', 96, 'Colorspace', 'gray');
im = double(imread(filename));
assert_isequal(im(:, :, 1), im(:, :, 2));
assert_isequal(im(:, :, 1), im(:, :, 3));
%=============================================================================
% other exportable objects
f2 = figure('Visible', 'off', 'Position', [100 100 560 420]);
t = tiledlayout(f2, 2, 2);
for k = 1:4
  nexttile(t);
  plot(1:5);
end
filename = fullfile(d, 'tiled.png');
exportgraphics(t, filename, 'Resolution', 96);
im = imread(filename);
assert_isapprox([size(im, 2), size(im, 1)], [453 367], 0, 2);
f3 = figure('Visible', 'off', 'Position', [100 100 560 420]);
p = uipanel(f3, 'Position', [0.1 0.1 0.5 0.5]);
axes(p);
plot(1:3);
filename = fullfile(d, 'panel.png');
exportgraphics(p, filename, 'Resolution', 96);
im = imread(filename);
assert_istrue(size(im, 2) <= 284 && size(im, 1) <= 214);
%=============================================================================
% an animated GIF grows one frame per call with Append
f4 = figure('Visible', 'off', 'Position', [100 100 300 200]);
ax4 = axes(f4);
filename = fullfile(d, 'anim.gif');
for k = 1:3
  plot(ax4, (1:10) * k);
  exportgraphics(ax4, filename, 'Append', k > 1, 'Resolution', 96);
end
% one graphic control block per frame
fid = fopen(filename, 'r');
bytes = fread(fid, Inf, 'uint8=>uint8')';
fclose(fid);
assert_isequal(nnz(bytes(1:end - 1) == 33 & bytes(2:end) == 249), 3);
%=============================================================================
% vector files
filename = fullfile(d, 'ax.svg');
exportgraphics(ax, filename, 'Resolution', 96);
txt = fileread(filename);
assert_istrue(contains(txt, '<text'));
filename = fullfile(d, 'ax.pdf');
exportgraphics(ax, filename);
assert_istrue(isfile(filename));
filename = fullfile(d, 'ax_image.pdf');
exportgraphics(ax, filename, 'ContentType', 'image');
assert_istrue(isfile(filename));
% with ContentType 'vector', the texts of an SVG file stay texts, as with 'auto'
filename = fullfile(d, 'ax_vector.svg');
exportgraphics(ax, filename, 'ContentType', 'vector');
vectorText = fileread(filename);
assert_istrue(contains(vectorText, '<text'));
assert_isequal(numel(strfind(vectorText, '<text')), numel(strfind(txt, '<text')));
assert_istrue(~contains(vectorText, '<image'));
%=============================================================================
assert_checkerror('exportgraphics(ax4, fullfile(d, ''x.png''), ''Append'', true)', ...
  _('Append is supported only for PDF and GIF files.'), 'Nelson:exportgraphics:invalidAppend');
assert_checkerror('exportgraphics(ax4, fullfile(d, ''x.xyz''))', ...
  _('File format ''xyz'' is not supported for export.'), 'Nelson:exportgraphics:invalidFormat');
assert_checkerror('exportgraphics(ax4, fullfile(d, ''noext''))', ...
  _('The file name must have a name and an extension.'), 'Nelson:exportgraphics:missingExtension');
assert_checkerror('exportgraphics(ax4, fullfile(d, ''x.png''), ''Resolution'', -1)', ...
  _('Resolution must be a positive number.'), 'Nelson:exportgraphics:invalidResolution');
assert_checkerror('exportgraphics(ax4, fullfile(d, ''x.png''), ''Padding'', ''loose'')', ...
  _('Padding must be ''figure'', ''tight'' or a nonnegative integer.'), 'Nelson:exportgraphics:invalidPadding');
assert_checkerror('exportgraphics(1:3, fullfile(d, ''x.png''))', ...
  _('Object is not valid for export.'), 'Nelson:exportgraphics:invalidHandle');
l = plot(ax4, 1:3);
assert_checkerror('exportgraphics(l, fullfile(d, ''x.png''))', ...
  _('Object is not valid for export.'), 'Nelson:exportgraphics:invalidHandle');
close([f, f2, f3, f4]);
rmdir(d, 's');
%=============================================================================
