const events = {

    update: function(ui) {
        syncAll(ui, this);
    },

    onFactorAdded: function(ui, data) {
        syncAll(ui, this);
        setTimeout(() => {
            if (ui && ui.factors && ui.factors.el) {
                ui.factors.el.scrollTop = ui.factors.el.scrollHeight;
            }
            if (data && data.item && data.item.controls && data.item.controls[0] && data.item.controls[0].$input) {
                const inp = data.item.controls[0].$input;
                if (typeof inp.scrollIntoView === 'function') {
                    inp.scrollIntoView({ block: 'nearest' });
                } else if (inp[0] && typeof inp[0].scrollIntoView === 'function') {
                    inp[0].scrollIntoView({ block: 'nearest' });
                }
                inp.focus();
            }
        }, 20);
    },

    onFactorChanged: function(ui) {
        syncAll(ui, this);
    },

    onFactorNameChange: function(ui) {
        // Avoid mid-typing snap-back or premature pruning when user temporarily clears a factor name
        let factorList = (ui && ui.factors) ? cloneVal(ui.factors.value(), [], this) : [];
        for (let i = 0; i < factorList.length; i++) {
            let f = factorList[i];
            if (!f) continue;
            let lbl = (f.label === undefined || f.label === null) ? '' : String(f.label).trim();
            let vars = Array.isArray(f.vars) ? f.vars : [];
            if (vars.length > 0 && lbl.length === 0) {
                return;
            }
        }
        syncAll(ui, this, { skipBlankFactorFill: true });
    },

    onObsVarsChanged: function(ui) {
        syncAll(ui, this);
    },

    onGroupVarChanged: function(ui) {
        syncAll(ui, this);
    },

    onUpdate_pathSupplier: function(ui) {
        let st = getModelState(ui, this);
        refreshSupplier(ui && ui.pathSupplier, st.modelVars, this);
    },

    onChange_pathSupplier: function() {
        // Handled via structuralModels sync in syncAll
    },

    onChange_structuralModels: function(ui) {
        cleanSelfStructural(ui, this);
    },

    onUpdate_medSupplier: function(ui) {
        let st = getModelState(ui, this);
        refreshSupplier(ui && ui.medSupplier, st.modelVars, this);
    },

    onMedAdded: function(ui) {
        // Do not call syncAll() here: jamovi emits listItemAdded once per column (3x per row)
        let st = getModelState(ui, this);
        ensureSupplierPopulated(ui && ui.medSupplier, st.modelVars, this);
        if (_medScrollTimer !== null) {
            clearTimeout(_medScrollTimer);
        }
        _medScrollTimer = setTimeout(() => {
            _medScrollTimer = null;
            if (ui && ui.mediations && ui.mediations.el) {
                ui.mediations.el.scrollTop = ui.mediations.el.scrollHeight;
            }
        }, 20);
    },

    onMedChanged: function(ui) {
        let st = getModelState(ui, this);
        let validSet = st.modelVars.length > 0 ? makeSet(st.modelVars) : null;
        cleanMediations(ui, this, validSet, null);
    },

    onUpdate_modSupplier: function(ui) {
        let st = getModelState(ui, this);
        refreshSupplier(ui && ui.modSupplier, st.modVars, this);
    },

    onModAdded: function(ui) {
        // Do not call syncAll() here: jamovi emits listItemAdded once per column (3x per row)
        let st = getModelState(ui, this);
        ensureSupplierPopulated(ui && ui.modSupplier, st.modVars, this);
        if (_modScrollTimer !== null) {
            clearTimeout(_modScrollTimer);
        }
        _modScrollTimer = setTimeout(() => {
            _modScrollTimer = null;
            if (ui && ui.moderations && ui.moderations.el) {
                ui.moderations.el.scrollTop = ui.moderations.el.scrollHeight;
            }
        }, 20);
    },

    onModChanged: function(ui) {
        let st = getModelState(ui, this);
        let validSet = st.modVars.length > 0 ? makeSet(st.modVars) : null;
        cleanModerations(ui, this, validSet, null);
    },

    onChange_covSupplier: function(ui) {
        if (ui && ui.covSupplier && ui.covPairs) {
            const U = getUtils(this);
            if (typeof U.itemsToValues === 'function') {
                let values = U.itemsToValues(ui.covSupplier.value() || []);
                pruneCovPairs(ui.covPairs, values, this);
            }
        }
    },

    onUpdate_covSupplier: function(ui) {
        let st = getModelState(ui, this);
        refreshSupplier(ui && ui.covSupplier, st.covVars, this);
    }
};

// Re-entrancy guard prevents synchronous customVariablesChanged -> supplier.update cascades
// from aborting syncAll() before suppliers and structuralModels are updated.
let _syncDepth = 0;
let _medScrollTimer = null;
let _modScrollTimer = null;

// Under jamovi jus: '3.0', utils is injected as a lexical global (not copied onto View `this`).
const getUtils = (ctx) => (typeof utils !== 'undefined' && utils) ? utils : (ctx || {});

// Null/undefined-safe deep clone (avoids jamovi utils.clone(undefined) JSON.parse crash
// and replaces deprecated View.cloneArray).
const cloneVal = function(v, fallback, ctx) {
    if (v === undefined || v === null) {
        return fallback;
    }
    const U = getUtils(ctx);
    if (typeof U.clone === 'function') {
        try {
            let c = U.clone(v, fallback);
            return (c === undefined || c === null) ? fallback : c;
        } catch (_e) {
            // Fall through to JSON clone
        }
    }
    try {
        let c = JSON.parse(JSON.stringify(v));
        return (c === undefined || c === null) ? fallback : c;
    } catch (_e) {
        return fallback;
    }
};

const makeSet = function(arr) {
    let set = {};
    if (!Array.isArray(arr)) return set;
    for (let i = 0; i < arr.length; i++) {
        let s = (arr[i] === undefined || arr[i] === null) ? '' : String(arr[i]).trim();
        if (s.length > 0) {
            set[s] = true;
        }
    }
    return set;
};

// Fix jamovi macOS HiddenScrollBarSupport (.mac-scroll-fix { overflow-y: hidden })
// and polish outcome header labels inside structuralModels for faster visual scanning.
const injectAmosCss = function() {
    if (typeof document === 'undefined' || !document.head)
        return;
    if (document.getElementById('easysem-ui-fix'))
        return;
    const style = document.createElement('style');
    style.id = 'easysem-ui-fix';
    style.textContent = [
        '.silky-option-list.multi-item.small-size,',
        '.silky-option-list.multi-item.normal-size,',
        '.silky-option-list.multi-item.largest-size,',
        '.silky-option-list.multi-item.large-size,',
        '.silky-option-list.multi-item.mac-scroll-fix {',
        '    overflow-y: auto !important;',
        '    overflow-x: hidden !important;',
        '    overscroll-behavior: contain;',
        '}',
        '.silky-option-list.multi-item.small-size::-webkit-scrollbar,',
        '.silky-option-list.multi-item.normal-size::-webkit-scrollbar,',
        '.silky-option-list.multi-item.largest-size::-webkit-scrollbar,',
        '.silky-option-list.multi-item.large-size::-webkit-scrollbar {',
        '    width: 8px;',
        '    display: block;',
        '}',
        '.silky-option-list.multi-item.small-size::-webkit-scrollbar-track,',
        '.silky-option-list.multi-item.normal-size::-webkit-scrollbar-track,',
        '.silky-option-list.multi-item.largest-size::-webkit-scrollbar-track,',
        '.silky-option-list.multi-item.large-size::-webkit-scrollbar-track {',
        '    background: #f1f5f9;',
        '}',
        '.silky-option-list.multi-item.small-size::-webkit-scrollbar-thumb,',
        '.silky-option-list.multi-item.normal-size::-webkit-scrollbar-thumb,',
        '.silky-option-list.multi-item.largest-size::-webkit-scrollbar-thumb,',
        '.silky-option-list.multi-item.large-size::-webkit-scrollbar-thumb {',
        '    background: #94a3b8;',
        '    border-radius: 4px;',
        '}',
        '.silky-option-list.multi-item.small-size::-webkit-scrollbar-thumb:hover,',
        '.silky-option-list.multi-item.normal-size::-webkit-scrollbar-thumb:hover,',
        '.silky-option-list.multi-item.largest-size::-webkit-scrollbar-thumb:hover,',
        '.silky-option-list.multi-item.large-size::-webkit-scrollbar-thumb:hover {',
        '    background: #64748b;',
        '}',
        '.silky-option-list .silky-control-label {',
        '    color: #1e3a5f;',
        '    font-weight: 600;',
        '    font-size: 12px;',
        '    padding: 2px 0 1px 0;',
        '}',
        '.silky-options-supplier-group .silky-target-list-header {',
        '    overflow: hidden;',
        '    text-overflow: ellipsis;',
        '}',
        '.silky-options-supplier-group .silky-option-list {',
        '    max-width: 100%;',
        '    box-sizing: border-box;',
        '}'
    ].join('\n');
    document.head.appendChild(style);
};

const refreshSupplier = function(ctrl, values, context) {
    const U = getUtils(context);
    if (!ctrl || typeof ctrl.setValue !== 'function' || typeof U.valuesToItems !== 'function')
        return;
    const fmt = (typeof FormatDef !== 'undefined' && FormatDef && FormatDef.variable)
        ? FormatDef.variable
        : undefined;
    ctrl.setValue(U.valuesToItems(values || [], fmt));
};

const ensureSupplierPopulated = function(ctrl, values, context) {
    if (!ctrl || typeof ctrl.value !== 'function') return;
    let cur = ctrl.value();
    if (!Array.isArray(cur) || cur.length === 0) {
        if (Array.isArray(values) && values.length > 0) {
            refreshSupplier(ctrl, values, context);
        }
    }
};

const applyOutcomeLabels = function(ui, modelVars) {
    if (!ui || !ui.structuralModels || typeof ui.structuralModels.applyToItems !== 'function')
        return;
    ui.structuralModels.applyToItems(0, (item, index) => {
        if (item && item.controls && item.controls[0] && index < modelVars.length) {
            item.controls[0].setPropertyValue('label', 'Outcome: ' + modelVars[index] + ' ←');
        }
    });
};

const updateFactorLabels = function(ui) {
    if (!ui || !ui.factors || typeof ui.factors.applyToItems !== 'function')
        return;
    ui.factors.applyToItems(0, (item, index) => {
        if (!item || !item.controls || !item.controls[0])
            return;
        let value = item.controls[0].value();
        if (!value || value.trim() === '') {
            item.controls[0].setValue('F' + (index + 1));
        }
    });
};

const uniqueStrings = function(arr) {
    let seen = {};
    let out = [];
    for (let i = 0; i < arr.length; i++) {
        let s = (arr[i] === undefined || arr[i] === null) ? '' : String(arr[i]).trim();
        if (s.length > 0 && !seen[s]) {
            seen[s] = true;
            out.push(s);
        }
    }
    return out;
};

// Exact same deterministic variable ordering used on the R backend (easysem.b.R):
// modelVars = unique(activeLatents (with >=1 indicator) concat obsVars)
const getModelState = function(ui, context) {
    let factorList = (ui && ui.factors) ? cloneVal(ui.factors.value(), [], context) : [];
    let activeLatents = [];
    let indicators = [];
    for (let i = 0; i < factorList.length; i++) {
        let f = factorList[i];
        if (!f) continue;
        let lbl = (f.label === undefined || f.label === null) ? '' : String(f.label).trim();
        let vars = Array.isArray(f.vars) ? f.vars : [];
        if (lbl.length > 0 && vars.length > 0) {
            activeLatents.push(lbl);
        }
        for (let j = 0; j < vars.length; j++) {
            if (vars[j]) indicators.push(String(vars[j]));
        }
    }
    activeLatents = uniqueStrings(activeLatents);
    indicators = uniqueStrings(indicators);

    let obsRaw = (ui && ui.obsVars) ? cloneVal(ui.obsVars.value(), [], context) : [];
    let obsVars = uniqueStrings(obsRaw);

    let grpVal = (ui && ui.groupVar) ? ui.groupVar.value() : null;
    let groupVar = (typeof grpVal === 'string' && grpVal.trim().length > 0) ? grpVal.trim() : '';

    let modelVars = uniqueStrings(activeLatents.concat(obsVars));
    let modVars = uniqueStrings(modelVars.concat(groupVar ? [groupVar] : []));
    let covVars = uniqueStrings(modelVars.concat(indicators));

    return { activeLatents, indicators, obsVars, groupVar, modelVars, modVars, covVars };
};

const detectLatentRename = function(prevLatents, curLatents) {
    if (!Array.isArray(prevLatents) || !Array.isArray(curLatents)) return null;
    if (prevLatents.length === 0 || prevLatents.length !== curLatents.length) return null;
    let diffCount = 0;
    let oldName = '';
    let newName = '';
    for (let i = 0; i < prevLatents.length; i++) {
        if (prevLatents[i] !== curLatents[i]) {
            diffCount++;
            oldName = prevLatents[i];
            newName = curLatents[i];
        }
    }
    if (diffCount !== 1 || !oldName || !newName) return null;
    if (prevLatents.indexOf(newName) !== -1 || curLatents.indexOf(oldName) !== -1) return null;
    return { oldName, newName };
};

const extractTermName = function(term) {
    if (Array.isArray(term)) {
        if (term.length === 0) return '';
        return (term[0] === undefined || term[0] === null) ? '' : String(term[0]).trim();
    }
    if (term === undefined || term === null) return '';
    return String(term).trim();
};

const renameInTermList = function(rawList, oldName, newName) {
    if (!Array.isArray(rawList)) return rawList;
    let out = [];
    for (let i = 0; i < rawList.length; i++) {
        let item = rawList[i];
        if (Array.isArray(item)) {
            let mapped = [];
            for (let k = 0; k < item.length; k++) {
                let s = (item[k] === undefined || item[k] === null) ? '' : String(item[k]).trim();
                mapped.push(s === oldName ? newName : item[k]);
            }
            out.push(mapped);
        } else if (typeof item === 'string') {
            out.push(item.trim() === oldName ? newName : item);
        } else {
            out.push(item);
        }
    }
    return out;
};

const filterTermList = function(rawList, validSet, excludeName) {
    if (!Array.isArray(rawList)) return [];
    let out = [];
    for (let i = 0; i < rawList.length; i++) {
        let item = rawList[i];
        let term = Array.isArray(item) ? item.slice() : (item ? [String(item)] : []);
        if (term.length === 0) continue;
        let ok = true;
        for (let k = 0; k < term.length; k++) {
            let nm = String(term[k]).trim();
            if (!validSet[nm] || nm === excludeName) {
                ok = false;
                break;
            }
        }
        if (ok) out.push(term);
    }
    return out;
};

const filterSlotTerms = function(rawList, validSet) {
    if (!Array.isArray(rawList)) return [];
    let out = [];
    for (let i = 0; i < rawList.length; i++) {
        let item = rawList[i];
        if (Array.isArray(item)) {
            if (item.length === 0) continue;
            let ok = true;
            for (let k = 0; k < item.length; k++) {
                let nm = (item[k] === undefined || item[k] === null) ? '' : String(item[k]).trim();
                if (!nm || !validSet[nm]) {
                    ok = false;
                    break;
                }
            }
            if (ok) out.push(item);
        } else {
            let nm = (item === undefined || item === null) ? '' : String(item).trim();
            if (nm && validSet[nm]) {
                out.push(item);
            }
        }
    }
    return out;
};

const cleanMediations = function(ui, context, validSet, rename) {
    if (!ui || !ui.mediations) return;
    let rows = cloneVal(ui.mediations.value(), [], context);
    if (!Array.isArray(rows) || rows.length === 0) return;
    let beforeJson = JSON.stringify(rows);

    for (let i = 0; i < rows.length; i++) {
        let row = rows[i];
        if (!row || typeof row !== 'object') continue;

        if (rename) {
            if (Array.isArray(row.predictor)) row.predictor = renameInTermList(row.predictor, rename.oldName, rename.newName);
            if (Array.isArray(row.mediator)) row.mediator = renameInTermList(row.mediator, rename.oldName, rename.newName);
            if (Array.isArray(row.outcome)) row.outcome = renameInTermList(row.outcome, rename.oldName, rename.newName);
        }

        if (validSet) {
            if (Array.isArray(row.predictor)) row.predictor = filterSlotTerms(row.predictor, validSet);
            if (Array.isArray(row.mediator)) row.mediator = filterSlotTerms(row.mediator, validSet);
            if (Array.isArray(row.outcome)) row.outcome = filterSlotTerms(row.outcome, validSet);
        }

        // Single-slot overwrite on predictor and outcome ONLY (mediator stays multi-item for parallel mediation)
        if (Array.isArray(row.predictor) && row.predictor.length > 1) {
            row.predictor = [row.predictor[row.predictor.length - 1]];
        }
        if (Array.isArray(row.outcome) && row.outcome.length > 1) {
            row.outcome = [row.outcome[row.outcome.length - 1]];
        }

        // Strip invalid self-matches (X == Y or M in {X, Y}) and dedupe M
        let xName = (Array.isArray(row.predictor) && row.predictor.length > 0) ? extractTermName(row.predictor[0]) : '';
        let yName = (Array.isArray(row.outcome) && row.outcome.length > 0) ? extractTermName(row.outcome[0]) : '';
        if (xName && yName && xName === yName) {
            row.outcome = [];
            yName = '';
        }
        if (Array.isArray(row.mediator)) {
            let seenM = {};
            let cleanM = [];
            for (let j = 0; j < row.mediator.length; j++) {
                let mName = extractTermName(row.mediator[j]);
                if (!mName || mName === xName || mName === yName || seenM[mName]) continue;
                seenM[mName] = true;
                cleanM.push(row.mediator[j]);
            }
            row.mediator = cleanM;
        }
    }

    if (JSON.stringify(rows) !== beforeJson) {
        ui.mediations.setValue(rows);
    }
};

const cleanModerations = function(ui, context, validSet, rename) {
    if (!ui || !ui.moderations) return;
    let rows = cloneVal(ui.moderations.value(), [], context);
    if (!Array.isArray(rows) || rows.length === 0) return;
    let beforeJson = JSON.stringify(rows);
    const keys = ['predictor', 'outcome', 'moderator'];

    for (let i = 0; i < rows.length; i++) {
        let row = rows[i];
        if (!row || typeof row !== 'object') continue;

        for (let k = 0; k < keys.length; k++) {
            let key = keys[k];
            if (rename && Array.isArray(row[key])) {
                row[key] = renameInTermList(row[key], rename.oldName, rename.newName);
            }
            if (validSet && Array.isArray(row[key])) {
                row[key] = filterSlotTerms(row[key], validSet);
            }
            if (Array.isArray(row[key]) && row[key].length > 1) {
                row[key] = [row[key][row[key].length - 1]];
            }
        }

        // Strip invalid self-matches (X == Y, W == Y, or W == X)
        let xName = (Array.isArray(row.predictor) && row.predictor.length > 0) ? extractTermName(row.predictor[0]) : '';
        let yName = (Array.isArray(row.outcome) && row.outcome.length > 0) ? extractTermName(row.outcome[0]) : '';
        let wName = (Array.isArray(row.moderator) && row.moderator.length > 0) ? extractTermName(row.moderator[0]) : '';
        if (xName && yName && xName === yName) {
            row.outcome = [];
            yName = '';
        }
        if (wName && ((yName && wName === yName) || (xName && wName === xName))) {
            row.moderator = [];
        }
    }

    if (JSON.stringify(rows) !== beforeJson) {
        ui.moderations.setValue(rows);
    }
};

const pruneCovPairs = function(covPairsCtrl, validValues, context) {
    if (!covPairsCtrl) return;
    const U = getUtils(context);
    if (typeof U.checkPairsValue === 'function') {
        U.checkPairsValue(covPairsCtrl, validValues || []);
    }
    // Real jamovi utils.checkPairsValue sets removed side to null, leaving half-blank rows.
    // Remove any half-blank or stale rows cleanly.
    let validSet = makeSet(validValues || []);
    let pairs = cloneVal(covPairsCtrl.value(), [], context);
    if (!Array.isArray(pairs)) return;
    let cleaned = [];
    let changed = false;
    for (let i = 0; i < pairs.length; i++) {
        let p = pairs[i];
        if (p && p.i1 && p.i2 && validSet[String(p.i1)] && validSet[String(p.i2)]) {
            cleaned.push(p);
        } else {
            changed = true;
        }
    }
    if (changed) {
        covPairsCtrl.setValue(cleaned);
    }
};

const syncAll = function(ui, context, opts) {
    if (_syncDepth > 0)
        return;
    _syncDepth++;
    try {
        injectAmosCss();
        if (!opts || !opts.skipBlankFactorFill) {
            updateFactorLabels(ui);
        }

        let st = getModelState(ui, context);
        if (context && !context.workspace) {
            context.workspace = {};
        }

        let prevLatents = (context && context.workspace && Array.isArray(context.workspace.prevActiveLatents))
            ? context.workspace.prevActiveLatents
            : null;
        let rename = detectLatentRename(prevLatents, st.activeLatents);

        // 1. Refresh all suppliers FIRST before touching customVariables
        refreshSupplier(ui && ui.pathSupplier, st.modelVars, context);
        refreshSupplier(ui && ui.medSupplier, st.modelVars, context);
        refreshSupplier(ui && ui.modSupplier, st.modVars, context);
        refreshSupplier(ui && ui.covSupplier, st.covVars, context);

        let modelValidSet = makeSet(st.modelVars);
        let modValidSet = makeSet(st.modVars);

        // 2. Sync structuralModels rows aligned to modelVars, preserving predictors by outcome name
        if (ui && ui.structuralModels) {
            let prevVars = (context && context.workspace && Array.isArray(context.workspace.prevModelVars))
                ? context.workspace.prevModelVars
                : null;
            let currentRows = cloneVal(ui.structuralModels.value(), [], context);
            let hasPrevMap = Boolean(prevVars && prevVars.length === currentRows.length);

            let savedByOutcome = {};
            if (hasPrevMap) {
                for (let i = 0; i < prevVars.length; i++) {
                    savedByOutcome[prevVars[i]] = currentRows[i];
                }
            }

            if (rename) {
                if (hasPrevMap) {
                    if (savedByOutcome.hasOwnProperty(rename.oldName) && !savedByOutcome.hasOwnProperty(rename.newName)) {
                        savedByOutcome[rename.newName] = savedByOutcome[rename.oldName];
                        delete savedByOutcome[rename.oldName];
                    }
                    let keys = Object.keys(savedByOutcome);
                    for (let k = 0; k < keys.length; k++) {
                        savedByOutcome[keys[k]] = renameInTermList(savedByOutcome[keys[k]], rename.oldName, rename.newName);
                    }
                } else {
                    for (let i = 0; i < currentRows.length; i++) {
                        currentRows[i] = renameInTermList(currentRows[i], rename.oldName, rename.newName);
                    }
                }
            }

            let newList = [];
            for (let i = 0; i < st.modelVars.length; i++) {
                let outcome = st.modelVars[i];
                let existing;
                if (hasPrevMap) {
                    // Newly added outcomes start empty instead of stealing predictors from index i
                    existing = savedByOutcome.hasOwnProperty(outcome) ? savedByOutcome[outcome] : [];
                } else {
                    // Initial load (.omv) without prior prevModelVars map
                    existing = (currentRows[i] !== undefined) ? currentRows[i] : [];
                }
                newList.push(filterTermList(existing, modelValidSet, outcome));
            }

            ui.structuralModels.setValue(newList);
            let labelVars = st.modelVars.slice();
            applyOutcomeLabels(ui, labelVars);
            setTimeout(() => applyOutcomeLabels(ui, labelVars), 0);
            if (context && context.workspace) {
                context.workspace.prevModelVars = labelVars;
            }
        }

        // 3. Rewrite (on rename) and prune stale references in mediations
        if (ui && ui.mediations) {
            cleanMediations(ui, context, modelValidSet, rename);
        }

        // 4. Rewrite (on rename) and prune stale references in moderations
        if (ui && ui.moderations) {
            cleanModerations(ui, context, modValidSet, rename);
        }

        // 5. Rewrite (on rename) and prune stale / half-blank covariance pairs
        if (ui && ui.covPairs) {
            if (rename) {
                let pairs = cloneVal(ui.covPairs.value(), [], context);
                if (Array.isArray(pairs)) {
                    let pairRenamed = false;
                    for (let i = 0; i < pairs.length; i++) {
                        let p = pairs[i];
                        if (!p || typeof p !== 'object') continue;
                        if (p.i1 === rename.oldName) {
                            p.i1 = rename.newName;
                            pairRenamed = true;
                        }
                        if (p.i2 === rename.oldName) {
                            p.i2 = rename.newName;
                            pairRenamed = true;
                        }
                    }
                    if (pairRenamed) {
                        ui.covPairs.setValue(pairs);
                    }
                }
            }
            pruneCovPairs(ui.covPairs, st.covVars, context);
        }

        if (context && context.workspace) {
            context.workspace.prevActiveLatents = st.activeLatents.slice();
        }

        // 6. Notify jamovi customVariables ONLY when activeLatents actually changed
        if (context && typeof context.setCustomVariables === 'function') {
            let latKey = JSON.stringify(st.activeLatents);
            if (!context.workspace || context.workspace.lastCustomLatents !== latKey) {
                if (context.workspace) {
                    context.workspace.lastCustomLatents = latKey;
                }
                let customVars = [];
                for (let i = 0; i < st.activeLatents.length; i++) {
                    customVars.push({ name: st.activeLatents[i], measureType: 'none', dataType: 'none', levels: [] });
                }
                context.setCustomVariables(customVars);
            }
        }
    } finally {
        _syncDepth--;
    }
};

const cleanSelfStructural = function(ui, context) {
    if (!ui || !ui.structuralModels) return;
    let st = getModelState(ui, context);
    let validSet = makeSet(st.modelVars);
    let rows = cloneVal(ui.structuralModels.value(), [], context);
    let changed = false;
    for (let i = 0; i < st.modelVars.length && i < rows.length; i++) {
        let orig = Array.isArray(rows[i]) ? rows[i] : [];
        let cleaned = filterTermList(orig, validSet, st.modelVars[i]);
        if (cleaned.length !== orig.length) {
            rows[i] = cleaned;
            changed = true;
        }
    }
    if (changed) {
        ui.structuralModels.setValue(rows);
    }
};

module.exports = events;
