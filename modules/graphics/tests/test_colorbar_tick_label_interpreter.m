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
% The tick labels of a colorbar follow its TickLabelInterpreter: 'latex' sets
% them as math in the serif font (a fraction as its numerator and denominator
% over a bar), 'none' shows them as they are, 'tex' reads TeX markup. Its
% Label follows its own Interpreter.
%=============================================================================
f = figure('Visible', 'off', 'Position', [100 100 560 320]);
a = axes(f);
imagesc(a, magic(4));
c = colorbar(a);
c.TickLabelInterpreter = 'latex';
c.Ticks = [2 8 14];
c.TickLabels = {'$\frac{1}{7}$', '$\alpha$', '$x^2$'};
c.Label.String = '$\sqrt{T}$';
c.Label.Interpreter = 'latex';
drawnow();
texts = displayTexts(f);
% the fraction is drawn as its numerator and its denominator, apart
asserts.istrue(any(strcmp(texts.text, '1')));
asserts.istrue(any(strcmp(texts.text, '7')));
asserts.isfalse(any(contains(texts.text, '$')));
asserts.isfalse(any(contains(texts.text, 'frac')));
% math letters are italic in the serif font
k = find(strcmp(texts.text, 'x'), 1);
asserts.istrue(texts.italic(k));
asserts.istrue(contains(texts.font{k}, 'serif'));
% the root of the Label is set too
asserts.istrue(any(strcmp(texts.text, 'T')));
asserts.isfalse(any(contains(texts.text, 'sqrt')));
%=============================================================================
c.TickLabelInterpreter = 'none';
c.TickLabels = {'a_b', '$x$', 'x^2'};
drawnow();
texts = displayTexts(f);
asserts.istrue(any(strcmp(texts.text, 'a_b')));
asserts.istrue(any(strcmp(texts.text, '$x$')));
asserts.istrue(any(strcmp(texts.text, 'x^2')));
%=============================================================================
c.TickLabelInterpreter = 'tex';
c.TickLabels = {'a_b', '\alpha', 'x^2'};
drawnow();
texts = displayTexts(f);
asserts.istrue(any(contains(texts.text, char(945))));
% the power is raised apart from its base
asserts.istrue(any(strcmp(texts.text, '2')));
asserts.isfalse(any(strcmp(texts.text, 'x^2')));
close(f);
%=============================================================================
function texts = displayTexts(f)
  s = jsondecode(nelson.graphics.internal.webDisplayList(f));
  p = s.primitives;
  if ~iscell(p)
    p = num2cell(p);
  end
  texts = struct('text', {{}}, 'font', {{}}, 'italic', []);
  for k = 1:numel(p)
    e = p{k};
    if strcmp(e.kind, 'text')
      texts.text{end + 1} = e.text;
      font = '';
      if isfield(e, 'font')
        font = e.font;
      end
      texts.font{end + 1} = font;
      texts.italic(end + 1) = isfield(e, 'italic') && e.italic;
    end
  end
end
%=============================================================================
