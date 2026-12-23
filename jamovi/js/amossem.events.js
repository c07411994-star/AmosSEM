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
        syncAll(ui, this);
    },

    onObsVarsChanged: function(ui) {
        syncAll(ui, this);
    },

    onGroupVarChanged: function(ui) {
        syncAll(ui, this);
    },

    onUpdate_pathSupplier: function(ui) {
        syncAll(ui, this);
    },

    onChange_pathSupplier: function() {
        // Handled via structuralModels sync in syncAll
    },

    onChange_structuralModels: function(ui) {
        cleanSelfStructural(ui, this);
    },

    onChange_covSupplier: function(ui) {
        if (ui && ui.covSupplier && ui.covPairs) {
            let values = this.itemsToValues(ui.covSupplier.value());
            this.checkPairsValue(ui.covPairs, values);
        }
    },

    onUpdate_covSupplier: function(ui) {
        syncAll(ui, this);
    },

    onUpdate_modSupplier: function(ui) {
        syncAll(ui, this);
    },

    onModAdded: function(ui) {
        syncAll(ui, this);
        setTimeout(() => {
            if (ui && ui.moderations && ui.moderations.el) {
                ui.moderations.el.scrollTop = ui.moderations.el.scrollHeight;
            }
        }, 20);
    },

    onModChanged: function(ui) {
        if (!ui || !ui.moderations) return;
        let rows = this.cloneArray(ui.moderations.value(), []);
        let changed = false;
        const keys = ['predictor', 'outcome', 'moderator'];
        for (let i = 0; i < rows.length; i++) {
            let row = rows[i];
            if (!row || typeof row !== 'object') continue;
            for (let k = 0; k < keys.length; k++) {
                let key = keys[k];
                if (Array.isArray(row[key]) && row[key].length > 1) {
                    row[key] = [row[key][row[key].length - 1]];
                    changed = true;
                }
            }
        }
        if (changed) {
            ui.moderations.setValue(rows);
        }
    }
};

// Fix jamovi macOS HiddenScrollBarSupport (.mac-scroll-fix { overflow-y: hidden })
// so users with 4+ latent variables can always scroll smoothly with a visible scrollbar.
const injectAmosCss = function() {
    if (typeof document === 'undefined' || !document.head)
        return;
    if (document.getElementById('amossem-ui-fix'))
        return;
    const style = document.createElement('style');
    style.id = 'amossem-ui-fix';
    style.textContent = [
        '.silky-option-list.multi-item.largest-size,',
        '.silky-option-list.multi-item.large-size,',
        '.silky-option-list.multi-item.mac-scroll-fix {',
        '    overflow-y: auto !important;',
        '    overflow-x: hidden !important;',
        '    overscroll-behavior: contain;',
        '}',
        '.silky-option-list.multi-item.largest-size::-webkit-scrollbar,',
        '.silky-option-list.multi-item.large-size::-webkit-scrollbar {',
        '    width: 8px;',
        '    display: block;',
        '}',
        '.silky-option-list.multi-item.largest-size::-webkit-scrollbar-track,',
        '.silky-option-list.multi-item.large-size::-webkit-scrollbar-track {',
        '    background: #f1f5f9;',
        '}',
        '.silky-option-list.multi-item.largest-size::-webkit-scrollbar-thumb,',
        '.silky-option-list.multi-item.large-size::-webkit-scrollbar-thumb {',
        '    background: #94a3b8;',
        '    border-radius: 4px;',
        '}',
        '.silky-option-list.multi-item.largest-size::-webkit-scrollbar-thumb:hover,',
        '.silky-option-list.multi-item.large-size::-webkit-scrollbar-thumb:hover {',
        '    background: #64748b;',
        '}'
    ].join('\n');
    document.head.appendChild(style);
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

// Exact same deterministic variable ordering used on the R backend (amossem.b.R):
// modelVars = unique(activeLatents (with >=1 indicator) concat obsVars)
const getModelState = function(ui, context) {
    let factorList = (ui && ui.factors) ? context.cloneArray(ui.factors.value(), []) : [];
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

    let obsRaw = (ui && ui.obsVars) ? context.cloneArray(ui.obsVars.value(), []) : [];
    let obsVars = uniqueStrings(obsRaw);

    let grpVal = (ui && ui.groupVar) ? ui.groupVar.value() : null;
    let groupVar = (typeof grpVal === 'string' && grpVal.trim().length > 0) ? grpVal.trim() : '';

    let modelVars = uniqueStrings(activeLatents.concat(obsVars));
    let modVars = uniqueStrings(modelVars.concat(groupVar ? [groupVar] : []));
    let covVars = uniqueStrings(modelVars.concat(indicators));

    return { activeLatents, indicators, obsVars, groupVar, modelVars, modVars, covVars };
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

const syncAll = function(ui, context) {
    injectAmosCss();
    updateFactorLabels(ui);

    let st = getModelState(ui, context);
    if (typeof context.setCustomVariables === 'function') {
        let customVars = [];
        for (let i = 0; i < st.activeLatents.length; i++) {
            customVars.push({ name: st.activeLatents[i], measureType: 'none', dataType: 'none', levels: [] });
        }
        context.setCustomVariables(customVars);
    }

    if (ui.pathSupplier) {
        ui.pathSupplier.setValue(context.valuesToItems(st.modelVars, FormatDef.variable));
    }
    if (ui.modSupplier) {
        ui.modSupplier.setValue(context.valuesToItems(st.modVars, FormatDef.variable));
    }
    if (ui.covSupplier) {
        ui.covSupplier.setValue(context.valuesToItems(st.covVars, FormatDef.variable));
    }

    if (ui.structuralModels) {
        let prevVars = (context.workspace && Array.isArray(context.workspace.prevModelVars))
            ? context.workspace.prevModelVars
            : null;
        let currentRows = context.cloneArray(ui.structuralModels.value(), []);

        // Map existing predictor rows by outcome name (or fall back to index on initial load)
        let savedByOutcome = {};
        if (prevVars && prevVars.length === currentRows.length) {
            for (let i = 0; i < prevVars.length; i++) {
                savedByOutcome[prevVars[i]] = currentRows[i];
            }
        }

        let validSet = {};
        for (let i = 0; i < st.modelVars.length; i++) {
            validSet[st.modelVars[i]] = true;
        }

        let newList = [];
        for (let i = 0; i < st.modelVars.length; i++) {
            let outcome = st.modelVars[i];
            let existing = savedByOutcome.hasOwnProperty(outcome)
                ? savedByOutcome[outcome]
                : (currentRows[i] !== undefined ? currentRows[i] : []);
            newList.push(filterTermList(existing, validSet, outcome));
        }

        ui.structuralModels.setValue(newList);
        if (typeof ui.structuralModels.applyToItems === 'function') {
            ui.structuralModels.applyToItems(0, (item, index) => {
                if (item && item.controls && item.controls[0] && index < st.modelVars.length) {
                    item.controls[0].setPropertyValue('label', 'Outcome: ' + st.modelVars[index] + ' ←');
                }
            });
        }
        if (context.workspace) {
            context.workspace.prevModelVars = st.modelVars.slice();
        }
    }
};

const cleanSelfStructural = function(ui, context) {
    if (!ui || !ui.structuralModels) return;
    let st = getModelState(ui, context);
    let validSet = {};
    for (let i = 0; i < st.modelVars.length; i++) {
        validSet[st.modelVars[i]] = true;
    }
    let rows = context.cloneArray(ui.structuralModels.value(), []);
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
