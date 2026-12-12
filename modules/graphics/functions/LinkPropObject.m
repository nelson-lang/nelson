%=============================================================================
% Copyright (c) 2026-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
classdef LinkPropObject < handle
  % Link returned by linkprop: the linked properties of its targets stay equal
  % while it exists and is enabled.
  properties (Dependent)
    Enabled
    PropertyNames
    Targets
  end
  properties (Hidden, SetAccess = private)
    Id = []
    Names = {}
    State = 'on'
  end
  methods
    function obj = LinkPropObject(objects, names)
      targets = linkPropTargets(objects);
      obj.Names = linkPropNames(targets, names);
      obj.Id = nelson.graphics.internal.graphicsLink('create', targets, obj.Names, false);
      nelson.graphics.internal.graphicsLink('sync', obj.Id);
    end
    %=========================================================================
    function value = get.Enabled(obj)
      value = obj.State;
    end
    %=========================================================================
    function set.Enabled(obj, value)
      obj.State = char(interactionOptionsOnOff(value, 'Enabled'));
      nelson.graphics.internal.graphicsLink('enabled', obj.Id, strcmp(obj.State, 'on'));
      % enabled again, the targets take the values of the first one
      nelson.graphics.internal.graphicsLink('sync', obj.Id);
    end
    %=========================================================================
    function value = get.PropertyNames(obj)
      value = obj.Names;
    end
    %=========================================================================
    function set.PropertyNames(obj, names)
      obj.Names = linkPropNames(obj.Targets, names);
      nelson.graphics.internal.graphicsLink('properties', obj.Id, obj.Names);
      nelson.graphics.internal.graphicsLink('sync', obj.Id);
    end
    %=========================================================================
    function value = get.Targets(obj)
      value = reshape(nelson.graphics.internal.graphicsLink('targets', obj.Id), 1, []);
    end
    %=========================================================================
    function set.Targets(obj, objects)
      nelson.graphics.internal.graphicsLink('targets', obj.Id, linkPropTargets(objects));
      nelson.graphics.internal.graphicsLink('sync', obj.Id);
    end
    %=========================================================================
    function addtarget(obj, objects)
      % addtarget(hlink, objects) links more objects, which take the linked values
      targets = obj.Targets;
      added = linkPropTargets(objects);
      obj.Targets = [targets, added(~linkPropMember(added, targets))];
    end
    %=========================================================================
    function removetarget(obj, objects)
      % removetarget(hlink, objects) takes objects out of the link
      targets = obj.Targets;
      nelson.graphics.internal.graphicsLink('targets', obj.Id, targets(~linkPropMember(targets, objects)));
    end
    %=========================================================================
    function addprop(obj, names)
      % addprop(hlink, names) links more properties
      obj.PropertyNames = [obj.Names, cellstr(names)];
    end
    %=========================================================================
    function removeprop(obj, names)
      % removeprop(hlink, names) stops linking properties
      kept = ~ismember(lower(obj.Names), lower(cellstr(names)));
      obj.Names = obj.Names(kept);
      nelson.graphics.internal.graphicsLink('properties', obj.Id, obj.Names);
    end
    %=========================================================================
    function delete(obj)
      if ~isempty(obj.Id)
        nelson.graphics.internal.graphicsLink('delete', obj.Id);
      end
    end
    %=========================================================================
    function disp(obj)
      names = sprintf('''%s''  ', obj.Names{:});
      fprintf('  LinkPropObject with properties:\n\n');
      fprintf('          Enabled: ''%s''\n', obj.State);
      fprintf('    PropertyNames: {%s}\n', strtrim(names));
      fprintf('          Targets: %s\n\n', linkPropTargetsText(obj.Targets));
    end
    %=========================================================================
    function display(obj, varargin)
      if nargin > 1 && ischar(varargin{1}) && ~isempty(varargin{1})
        fprintf('%s =\n\n', varargin{1});
      end
      disp(obj);
    end
    %=========================================================================
  end
end
%=============================================================================
