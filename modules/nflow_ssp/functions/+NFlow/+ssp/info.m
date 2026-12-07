%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function s = info(sspFile)
  % Summary of an SSP package (.ssp) or system structure description (.ssd).
  %   s = NFlow.ssp.info(sspFile)
  %
  %   s.name              name of the system structure
  %   s.components        struct array {name, source, type, implementation,
  %                       parameterSources, inlineParameters}: the components
  %                       of the root system and of its nested systems
  %   s.connections       struct array {startElement, startConnector,
  %                       endElement, endConnector}
  %   s.systemConnectors  struct array {name, kind}: connectors of the root system
  %   s.version           SSP version of the description ('1.0', '2.0')
  %   s.variant           variant read (root .ssd of the package)
  %   s.variants          cell of every variant of the package
  %   s.valid             true when the package passes NFlow.ssp.validate
  %   s.validation        NFlow.ssp.validate report
  %   s.exportableTo10    true when the content can be written as SSP 1.0
  %                       without loss
  %   s.exportIssues      cell of the reasons it cannot
  %   s.diagnostics       NFlow.ssp.read diagnostics
  narginchk(1, 1);
  sspFile = convertStringsToChars(sspFile);
  if ~ischar(sspFile) || ~isfile(sspFile)
    error('Nelson:nflow_ssp:sspNotFound', 'SSP file not found: %s', char(sspFile));
  end
  pkg = NFlow.ssp.read(sspFile);
  doc = pkg.ssd;
  s = struct();
  s.name = doc.name;
  components = struct('name', {}, 'source', {}, 'type', {}, 'implementation', {}, ...
    'parameterSources', {}, 'inlineParameters', {});
  connections = struct('startElement', {}, 'startConnector', {}, 'endElement', {}, 'endConnector', {});
  [s.components, s.connections] = collect(doc.system, components, connections);
  s.systemConnectors = struct('name', {}, 'kind', {});
  for k = 1:numel(doc.system.connectors)
    c = doc.system.connectors(k);
    s.systemConnectors(end + 1) = struct('name', c.name, 'kind', c.kind);
  end
  s.version = pkg.version;
  s.variant = pkg.variant;
  s.variants = pkg.variants;
  [s.valid, s.validation] = NFlow.ssp.validate(sspFile);
  d = NFlow.ssp.write([tempname(), '.ssp'], pkg, 'SSPVersion', '1.0', 'DryRun', true);
  if isempty(d)
    issues = d;
  else
    issues = d(strcmp({d.level}, 'error'));
  end
  s.exportableTo10 = isempty(issues);
  s.exportIssues = cell(1, numel(issues));
  for k = 1:numel(issues)
    s.exportIssues{k} = sprintf('%s: %s', issues(k).where, issues(k).message);
  end
  s.diagnostics = pkg.diagnostics;
end
%=============================================================================
function [components, connections] = collect(sys, components, connections)
  for k = 1:numel(sys.elements)
    e = sys.elements(k);
    switch e.kind
      case 'Component'
        sources = {};
        inline = struct();
        for b = 1:numel(e.parameterBindings)
          binding = e.parameterBindings(b);
          if ~isempty(binding.source)
            sources{end + 1} = binding.source; %#ok<AGROW>
          elseif ~isempty(binding.values)
            inline = ssp_parameter_values(binding.values, inline);
          end
        end
        components(end + 1) = struct('name', e.name, 'source', e.source, 'type', e.type, ...
          'implementation', e.implementation, 'parameterSources', {sources}, ...
          'inlineParameters', inline); %#ok<AGROW>
      case 'System'
        [components, connections] = collect(e.system, components, connections);
    end
  end
  for k = 1:numel(sys.connections)
    c = sys.connections(k);
    connections(end + 1) = struct('startElement', c.startElement, 'startConnector', c.startConnector, ...
      'endElement', c.endElement, 'endConnector', c.endConnector); %#ok<AGROW>
  end
end
%=============================================================================
