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
% uiimage: defaults of the reference, image sources, web description and click
d = tempdir();
uf = uifigure('Visible', 'off');
im = uiimage(uf);
assert_isequal(im.Type, 'uiimage');
assert_isequal(im.Position, [100 100 100 100]);
assert_isequal(im.ScaleMethod, 'fit');
assert_isequal(im.ImageSource, '');
assert_isequal(im.BackgroundColor, 'none');
assert_isequal(im.HorizontalAlignment, 'center');
assert_isequal(im.VerticalAlignment, 'center');
assert_isequal(im.URL, '');
assert_isequal(im.AltText, '');
names = properties(im);
assert_istrue(all(ismember({'ImageSource', 'ScaleMethod', 'ImageClickedFcn', 'URL', 'AltText'}, names)));
assert_isfalse(any(strcmp(names, 'Units')));
%=============================================================================
for m = {'fit', 'fill', 'none', 'scaledown', 'scaleup', 'stretch'}
  im.ScaleMethod = m{1};
  assert_isequal(im.ScaleMethod, m{1});
end
failed = false;
try
  im.ScaleMethod = 'zoom';
catch
  failed = true;
end
assert_istrue(failed);
%=============================================================================
% a pixel array travels as icon pixels, a file as a data URL
im.ImageSource = uint8(cat(3, 255 * ones(4, 6), zeros(4, 6), zeros(4, 6)));
c = controlOfStyle(jsondecode(nelson.graphics.internal.webDisplayList(uf)), 'image');
assert_isequal(c.icon.width, 6);
assert_isequal(c.icon.height, 4);
pngFile = [d, 'test_uiimage_source.png'];
imwrite(uint8(255 * rand(8, 8, 3)), pngFile);
im.ImageSource = pngFile;
c = controlOfStyle(jsondecode(nelson.graphics.internal.webDisplayList(uf)), 'image');
assert_istrue(startsWith(c.data.src, 'data:image/png;base64,'));
delete(pngFile);
%=============================================================================
im.UserData = 0;
im.ImageClickedFcn = @(src, event) set(src, 'UserData', get(src, 'UserData') + 1);
nelson.graphics.internal.webUicontrolAction(im, 0, '');
drawnow();
assert_isequal(im.UserData, 1);
delete(uf);
%=============================================================================
%=============================================================================
function c = controlOfStyle(dl, style)
  c = [];
  controls = dl.controls;
  for k = 1:numel(controls)
    if iscell(controls)
      item = controls{k};
    else
      item = controls(k);
    end
    if strcmp(item.style, style)
      c = item;
      return
    end
  end
end
%=============================================================================
