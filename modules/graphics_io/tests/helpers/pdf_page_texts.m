%=============================================================================
% Copyright (c) 2026-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function texts = pdf_page_texts(filename)
  % The texts a PDF page written by Nelson draws with its embedded fonts: the glyph
  % numbers of each one read through the ToUnicode map of its font, with its position.
  % the bytes as they are: the compressed fonts are not text
  fid = fopen(filename, 'rb');
  content = fread(fid, Inf, 'uint8=>char')';
  fclose(fid);
  % a zero byte would end the text for the searches
  content(content == char(0)) = char(1);
  fonts = regexp(content, '/E(\d+) (\d+) 0 R', 'tokens');
  maps = containers.Map('KeyType', 'char', 'ValueType', 'any');
  for k = 1:numel(fonts)
    if isKey(maps, fonts{k}{1})
      continue
    end
    font = pdfObject(content, fonts{k}{2});
    unicode = regexp(font, '/ToUnicode (\d+) 0 R', 'tokens', 'once');
    pairs = regexp(pdfObject(content, unicode{1}), '<([0-9A-F]{4})> <([0-9A-F]+)>', 'tokens');
    glyphs = containers.Map('KeyType', 'double', 'ValueType', 'char');
    for p = 1:numel(pairs)
      glyphs(hex2dec(pairs{p}{1})) = utf16Text(pairs{p}{2});
    end
    maps(fonts{k}{1}) = glyphs;
  end
  shown = regexp(content, '([-0-9.]+) ([-0-9.]+) Tm\n/E(\d+) [0-9.]+ Tf <([0-9A-F]*)> Tj', 'tokens');
  texts = repmat(struct('text', '', 'x', 0, 'y', 0, 'font', ''), 1, numel(shown));
  for k = 1:numel(shown)
    glyphs = maps(shown{k}{3});
    hex = shown{k}{4};
    characters = cell(1, numel(hex) / 4);
    for g = 1:numel(characters)
      characters{g} = glyphs(hex2dec(hex(4 * g - 3:4 * g)));
    end
    texts(k) = struct('text', [characters{:}], 'x', str2double(shown{k}{1}), ...
      'y', str2double(shown{k}{2}), 'font', shown{k}{3});
  end
end
%=============================================================================
function body = pdfObject(content, number)
  start = strfind(content, [char(10), number, ' 0 obj', char(10)]);
  body = content(start(1) + numel(number) + 7:end);
  stop = strfind(body, 'endobj');
  body = body(1:stop(1) - 1);
end
%=============================================================================
function text = utf16Text(hex)
  units = hex2dec(reshape(hex, 4, []).');
  text = native2unicode(typecast(uint16(units(:).'), 'uint8'), 'UTF-16LE');
end
%=============================================================================
