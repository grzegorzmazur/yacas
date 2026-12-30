/* global $, CodeMirror, MathBar, MathJax, Plotly, vis, yacas */

"use strict";

// vis-network needs these functions, which Qt WebEngine has since 6.6
[["toReversed", "reverse"], ["toSorted", "sort"]].forEach(function ([name, inPlace]) {
    if (Array.prototype[name] === undefined)
        Object.defineProperty(Array.prototype, name, {
            value: function () {
                return Array.from(this)[inPlace](...arguments);
            },
            configurable: true,
            writable: true
        });
});

// MathJax takes its configuration from here when it is loaded
window.MathJax = {
    loader: {
        load: ["input/tex", "output/chtml"],
        paths: {}
    },
    tex: {
        packages: ["base", "ams", "newcommand", "noundefined"]
    },
    output: {
        font: "mathjax-newcm",
        scale: 0.8,
        displayAlign: "left",
        displayIndent: "0",
        displayOverflow: "linebreak"
    },
    startup: {
        typeset: false
    }
};

var currentExpression = 1;
var numberOfLines = 1;
var currentInputCell = null;

function findPreviousExpression(number) {
    var previous = $("#expression_" + number).prev("tbody");
    if (previous.length === 0)
        return null; //First row
    return previous[0].id.split("_")[1];

}

function findNextExpression(number) {
    var next = $("#expression_" + number).next("tbody");
    if (next.length === 0)
        return null; //First row
    return next[0].id.split("_")[1];

}

function goto(number) {
    if (number === "0")
        $("#inputExpression")[0].editor.focus();
    else
        $("#expression_" + number).find("textarea")[0].editor.focus();
}

function goUp(number) {
    var prev = findPreviousExpression(number);
    if (prev === null)
        return false;
    goto(prev);
    return true;
}

function goDown(number) {
    var next = findNextExpression(number);
    if (next === null)
        return false;
    goto(next);
    return true;
}

function submitenter(input, event) {
    if (event.which === 13 && event.shiftKey) {
        $("#inputExpression")[0].editor.save();
        const value = $("#inputExpression")[0].editor.getValue();
        calculate(value);
        return false;
    }
    if (event.which === 38 && event.ctrlKey) {
        goUp(0);
        return false;
    }

    return true;
}

function hint(cm) {
    return new Promise(function (accept) {
        var cursor = cm.getCursor();
        var line = cm.getLine(cursor.line);

        var start = cursor.ch;
        var end = cursor.ch;

        // ' is allowed in names
        while (start && /[\w']/.test(line.charAt(start - 1)))
            --start;

        while (end < line.length && /[\w']/.test(line.charAt(end)))
            ++end;

        var word = line.slice(start, end);

        yacas.complete(word, function (hints) {
            return accept({
                list: hints,
                from: CodeMirror.Pos(cursor.line, start),
                to: CodeMirror.Pos(cursor.line, end)
            });
        });
    });
}

// The yacas mode of CodeMirror knows only ASCII letters. It doesn't move past
// other characters, which stops CodeMirror with an error.
function defineYacasMode() {
    CodeMirror.defineMode("yacas-unicode", function (config) {
        const mode = CodeMirror.getMode(config, "yacas");
        const token = mode.token;

        mode.token = function (stream, state) {
            const style = token(stream, state);
            if (stream.pos > stream.start)
                return style;
            stream.next();
            return "variable-2";
        };

        return mode;
    });
}

// returns a promise, which is fulfilled when expressions can be evaluated
function load() {

    const mathBarReady = MathBar.initializeFunctions("mathbar/functions.json");

    defineYacasMode();

    $(window).on("resize", function () {

        var w = $("body").width() - $("#Elements>tbody>tr>td:first-child").innerWidth() - 10; //10 is for padding in the td.Out element
        $(".resizable").each(function () {
            var maxwidth = $(this).resizable("option", "maxWidth");
            if ($(this).width() > w || $(this).width() === maxwidth)
                $(this).width(w);
        });
        $(".resizable").resizable("option", "maxWidth", w);
        // $( ".CodeMirror").width( w - 2 );

        return true;
    });

    // long expressions are broken into lines that fit
    let width = $("#Elements").width();
    $(window).on("resize", debounce(function () {
        if ($("#Elements").width() !== width) {
            width = $("#Elements").width();
            typesetAll();
        }
    }, 250));

    CodeMirror.defaults["lineNumbers"] = false;
    CodeMirror.defaults["mode"] = { name: "yacas-unicode" };
    CodeMirror.defaults["matchBrackets"] = true;
    CodeMirror.defaults["autoCloseBrackets"] = '()[]{}""';
    CodeMirror.defaults["readOnly"] = false;
    CodeMirror.defaults["lineWrapping"] = true;
    CodeMirror.defaults["hintOptions"] = { hint: hint };

    if (/Mac/.test(navigator.platform))
        CodeMirror.defaults["extraKeys"] = { "Cmd-Space": "autocomplete" };
    else
        CodeMirror.defaults["extraKeys"] = { "Ctrl-Space": "autocomplete" };


    var editor = CodeMirror.fromTextArea(document.getElementById("inputExpression"));
    $("#inputExpression")[0].editor = editor;
    $(editor.getInputField()).keydown(function (event) {
        return submitenter(this, event);
    });
    editor.on("change", function () {
        yacas.on_contentsChanged();
    });
    editor.on("focus", function (editor) {
        currentInputCell = editor;
    });

    currentInputCell = editor;    

    $("#Elements").on("contextmenu", ".Expression > .Out", showOutputMenu);

    return mathBarReady;
}


// the menu of an output, opened with the right mouse button
function showOutputMenu(event) {
    const output = $(event.currentTarget).closest("tbody").find("[id^=output_]")[0];

    const menu = $("<ul>", { class: "OutputMenu" });
    const close = function (e) {
        if (e.type === "keydown" ? e.key === "Escape" : !$.contains(menu[0], e.target)) {
            $(document).off("mousedown keydown", close);
            menu.remove();
        }
    };
    const add = function (title, text) {
        $("<li>").append($("<div>").text(title)).appendTo(menu).on("click", function () {
            yacas.copyToClipboard(text);
            $(document).off("mousedown keydown", close);
            menu.remove();
        });
    };

    if (output.texCode !== undefined)
        add("Copy TeX", output.texCode);
    add("Copy Yacas Expression", output.yacasExpression);

    menu.appendTo("body").menu().position({ my: "left top", at: "left top", of: event, collision: "fit" });
    $(document).on("mousedown keydown", close);

    event.preventDefault();
}

// Expressions are typeset one after another, because MathJax loads parts of
// its fonts when they are needed.
let mathQueue = Promise.resolve();

function typeset(output) {
    mathQueue = mathQueue.then(function () {
        return MathJax.startup.promise;
    }).then(function () {
        return showMath(output);
    }).catch(function (error) {
        console.error("MathJax: " + error);
        $(output).children(".Math").text(output.yacasExpression);
    });
}

async function showMath(output) {
    const element = $(output).children(".Math");
    const options = MathJax.getMetricsFor(output);
    options.display = true;
    // MathJax breaks lines before it scales them
    const scale = MathJax.config.chtml.scale;
    options.containerWidth /= scale;

    // On the screen, lines with many powers are a bit wider than MathJax
    // reckons. If they don't fit, they are broken again for a smaller width.
    for (let attempt = 0; attempt < 5; ++attempt) {
        const math = await MathJax.tex2chtmlPromise(output.texCode, options);
        if ($(math).find("mjx-merror").length > 0) {
            element.empty().append($("<span>", { class: "Text" }).text(output.yacasExpression));
            return;
        }

        element.empty().append(math);
        // adds the styles for new characters
        MathJax.startup.document.clear();
        MathJax.startup.document.updateDocument();

        const width = element[0].clientWidth;
        const excess = () => element[0].scrollWidth - width;
        // the browser loads the fonts when it needs the widths
        if (excess() >= 0)
            await document.fonts.ready;
        // much more means that there is no place for a break
        if (excess() <= 0 || excess() > width / 20)
            return;

        options.containerWidth -= (excess() + 1) / scale;
    }
}

function typesetAll() {
    $("[id^=output_]").each(function () {
        if (this.texCode !== undefined)
            typeset(this);
    });
}

// font is the name of a MathJax font, and scale is in percent
function changeMathFont(font, scale) {
    mathQueue = mathQueue.then(function () {
        return MathJax.startup.promise;
    }).then(function () {
        MathJax.config.loader.paths[font] = "[fonts]/" + font + "-font";
        return MathJax.loader.load("[" + font + "]/chtml");
    }).then(function () {
        const config = MathJax.config.chtml;
        if (config.font === font && config.scale === scale / 100)
            return;

        const resolvePath = MathJax._.components.package.Package.resolvePath;

        config.font = font;
        config.fontData = Object.values(MathJax._.output.fonts[font].chtml_ts)[0];
        config.fontURL = resolvePath("[" + font + "]/chtml/woff2", false);
        config.dynamicPrefix = "[" + font + "]/chtml/dynamic";
        config.scale = scale / 100;

        MathJax.startup.getComponents();
        typesetAll();
    }).catch(function (error) {
        console.error("MathJax: " + error);
    });
}

function updateInputNumber(updatedNumber) {
    $("#inputCounter").html("in " + updatedNumber + ":");
}

function clearInput() {
    $("#inputExpression").val("");
    $("#inputExpression")[0].editor.setValue("");
}

function addInputEditor(lineid, number, value, rootElementID) {

    var $row = $("<tr>", { class: "In" });

    var $tdnumber = $("<td>").append("in  " + number + ":");

    var $textarea = $("<textarea>", { class: "InputTextarea" }).val(value);
    var $tdinput = $("<td>").append($textarea);

    $row.append($tdnumber).append($tdinput);

    $(rootElementID).append($row);

    var editor = CodeMirror.fromTextArea($textarea[0]);

    editor.number = lineid;

    $textarea[0].editor = editor;
    editor.calculatedExpression = value;

    editor.on("keydown", function (editor, event) {

        if (event.which === 13 && event.shiftKey) {
            editor.save();
            event.preventDefault();
            processChange(editor.getValue(), editor.number, null);
        }

        if (event.which === 38 && event.ctrlKey)
            goUp(editor.number);

        if (event.which === 40 && event.ctrlKey)
            goDown(editor.number);

    });

    editor.on("change", function (editor) {
        yacas.on_contentsChanged();

        const $tbody = $(editor.getTextArea()).parents("tbody");
        if (!$tbody.hasClass("New"))
            $tbody.toggleClass("Modified", editor.getValue() !== editor.calculatedExpression);
    });

    editor.on("focus", function (editor) {
        currentInputCell = editor;
    });

    return editor;
}

function addOutput(lineid, number, rootElementID) {
    var outputID = "output_" + lineid;

    var $row = $("<tr>", { class: "Out" });

    $row.append("<td>out " + number + ":</td>");
    $row.append("<td><div id='" + outputID + "' ></div></td>");

    $(rootElementID).append($row);
    $("#" + outputID).append("<img src='yacas_gui/progressbar.indicator.gif' width='20' ></img>");
}

function addSideEffects(number, sideEffects, rootElementID) {
    // Nl() can be a line break of Windows, if the scripts have them
    const text = sideEffects.replace(/\r\n/g, "\n");

    var row = $("<tr></tr>").insertBefore(rootElementID);
    row.append("<td></td>");
    row.append($("<td>").append($("<span>", { class: "SideEffects" }).text(text)));
}

function debounce(func, wait, immediate) {
    var timeout;
    return function () {
        let context = this, args = arguments;
        let later = function () {
            timeout = null;
            if (!immediate)
                func.apply(context, args);
        };
        let callNow = immediate && !timeout;
        clearTimeout(timeout);
        timeout = setTimeout(later, wait);
        if (callNow)
            func.apply(context, args);
    };
}

function printResults(result) {
    var number = result["idx"];
    var outputID = "output_" + number;

    var ExpressionElement = $("#expression_" + number);

    // the cell has been deleted in the meantime
    if (ExpressionElement.length === 0)
        return;

    if (result.hasOwnProperty("side_effects")) {
        var outRow = ExpressionElement.children(".Out");
        addSideEffects(number, result["side_effects"], outRow);
    }

    var output = $("#" + outputID);

    output.addClass(result["type"]);

    ExpressionElement.removeClass("Modified New Error Expression");
    ExpressionElement.addClass(result["type"]);

    output.text("");

    if (result["type"] === "Expression") {

        output.addClass("outside").append($("<div>", { class: "Math" }));
        output[0].yacasExpression = result["expression"];
        output[0].texCode = result["tex_code"];

        if (result["tex_code"] !== undefined)
            typeset(output[0]);
        else
            output.children(".Math").append($("<span>", { class: "Text" }).text(result["expression"]));

        if (MathBar.supportsExpressionType(result["expression_type"], result["variables"].length)) {

            let options = {};
            options["layout"] = "singleline";
            options["VIF"] = "max";
            options["type"] = result["expression_type"];

            if (result["variables"].length > 0) {
                options["type"] = options["type"] + "_" + result["variables"].length;
                options["defaultParameters"] = {};
                options["defaultParameters"]["variable"] = result["variables"];
            }

            var bar = new MathBar(outputID, options, function (result, outputID) {
                parseMathBarResult(result, outputID);
            });

        }

    } else if (result["type"] === "Error") {

        output.text(result["error_message"]);

    } else if (result["type"] === "Plot2D") {
        let data = [];

        for (let i = 0; i < result["plot2d_data"].length; ++i) {
            let x = [];
            let y = [];
            const d = result["plot2d_data"][i]["data"];
            for (let j = 0; j < d.length; ++j) {
                x.push(d[j][0]);
                y.push(d[j][1]);
            }
            data.push({
                type: "scatter",
                name: result["plot2d_data"][i]["label"],
                x: x,
                y: y,
            });
        }

        const layout = {
            autosize: true,
            margin: {
                l: 0,
                r: 0,
                b: 0,
                t: 16
            },
            xaxis: {
                automargin: true,
            },
            yaxis: {
                automargin: true,
            }
        };

        const options = {
            responsive: true
        };

        Plotly.newPlot(output[0], data, layout, options);

        output.resizable({
            handles: "s,e",
            minWidth: 200,
            minHeight: 200,
            resize: function (e, info) {
                Plotly.relayout(output[0], { height: info["size"]["height"] });
                return true;
            }
        });

        output.addClass("resizable");

    } else if (result["type"] === "Plot3D") {
        let data = [];

        for (let i = 0; i < result["plot3d_data"].length; ++i) {
            let x = [];
            let y = [];
            let z = [];
            const d = result["plot3d_data"][i]["data"];
            for (let j = 0; j < d.length; ++j) {
                // where the function has no finite value
                if (d[j][2] === null)
                    continue;
                x.push(d[j][0]);
                y.push(d[j][1]);
                z.push(d[j][2]);
            }
            data.push({
                type: "mesh3d",
                opacity: 0.8,
                x: x,
                y: y,
                z: z
            });
        }

        const layout = {
            autosize: true,
            margin: {
                l: 0,
                r: 0,
                b: 8,
                t: 16
            }
        };

        const options = {
            responsive: true
        };

        Plotly.newPlot(output[0], data, layout, options);

        output.resizable({
            handles: "s",
            minWidth: 200,
            minHeight: 200,
            resize: function (e, info) {
                Plotly.relayout(output[0], { height: info["size"]["height"] });
                return true;
            }
        });

        output.addClass("resizable");

    } else if (result["type"] === "Graph") {
        const vertices = result["graph_vertices"];
        const noVertices = vertices.length;

        let visVertices = [];

        for (let i = 0; i < noVertices; ++i)
            visVertices.push({ id: i + 1, label: vertices[i] });

        const edges = result["graph_edges"];
        const noEdges = edges.length;

        let visEdges = [];

        for (let i = 0; i < noEdges; ++i) {
            var arrows = "to";
            if (edges[i].bi)
                arrows += ",from";
            visEdges.push({ from: edges[i].from, to: edges[i].to, arrows: arrows });
        }

        let data = {
            nodes: visVertices,
            edges: visEdges
        };
        let options = {};

        let network = new vis.Network(output[0], data, options);

        const width = output.width();

        output.resizable({ maxWidth: width, minWidth: 200, minHeight: 200 });
        output.addClass("resizable");
    }
}

function removeOldResults(number) {
    $("#expression_" + number).remove();
}

function addExpressionCells(lineId, expressionId, value, rootElementId, expressionClass) {
    $("<tbody>", { id: "expression_" + lineId, class: expressionClass }).insertBefore(rootElementId);
    addInputEditor(lineId, expressionId, value, "#expression_" + lineId);
    addOutput(lineId, expressionId, "#expression_" + lineId);
}

function calculateAt(value, rootElementId) {
    addExpressionCells(numberOfLines, currentExpression, value, "#" + rootElementId, "New");

    yacas.eval(numberOfLines, value);

    currentExpression++;
    numberOfLines++;
}

function calculate(value) {
    calculateAt(value, "expression_0");
    clearInput();
    yacas.on_contentsChanged();
}

// opening a notebook doesn't change it, unlike calculate()
function openNotebook(inputs) {
    inputs.forEach(function (value) {
        calculateAt(value, "expression_0");
    });
}

function parseMathBarResult(value, outputID) {
    const number = outputID.split("_")[1];
    const nextNumber = findNextExpression(number);
    calculateAt(value, "expression_" + nextNumber);
    goto(nextNumber);
    yacas.on_contentsChanged();
}

function processChange(value, number) {
    if ($("#expression_" + number).hasClass("NotToCalculate")) {
        $("#expression_" + number).removeClass("NotToCalculate");
        return;
    }

    const expressionClass = $("#expression_" + number).attr("class");

    addExpressionCells(numberOfLines, currentExpression, value, "#expression_" + number, expressionClass);

    yacas.eval(numberOfLines, value);

    goDown(number);

    currentExpression++;
    numberOfLines++;

    removeOldResults(number);
}

function evaluateCurrent() {
    var $tbody = $(document.activeElement).parents("tbody");
    var $input = $tbody.find(".InputTextarea");

    if ($input.length) {
        var editor = $input[0].editor;
        processChange(editor.getValue(), editor.number, null);
        return;
    }

    $input = $tbody.find("#inputExpression");


    if ($input.length) {
        var inputVal = $input[0].editor.getValue();
        if (inputVal !== "")
            calculate(inputVal);
    }
}


function evaluateAll() {
    $(".InputTextarea").each(function () {
        var editor = this.editor;
        processChange(editor.getValue(), editor.number, null);
    });

    var $input = $("#inputExpression");
    if ($input.length) {
        var inputVal = $input[0].editor.getValue();
        if (inputVal !== "")
            calculate(inputVal);
    }

    $input.focus();
}



function getAllInputs() {
    let inputs = [];
    $(".InputTextarea").each(function () {
        inputs.push(this.editor.getValue());

    });
    let inputVal = $("#inputExpression")[0].editor.getValue();
    if (inputVal !== "")
        inputs.push(inputVal);
    return inputs;
}

function previousCell() {
    const focused = $(":focus").parents("tbody");

    if (focused.length === 0)
        return;

    const number = $(focused)[0].id.split("_")[1];
    goUp(number);
}

function nextCell() {
    const focused = $(":focus").parents("tbody");

    if (focused.length === 0)
        return;

    const number = $(focused)[0].id.split("_")[1];
    goDown(number);
}


function insertElement(whetherAfterOrBefore) {
    const focused = $(":focus").parents("tbody");

    if (focused.length === 0)
        return;

    let element = $("<tbody id='expression_" + numberOfLines + "' class='New'></tbody");
    let value = "";
    let clickNew = true;

    //Special case when inserting after last input (expression_0)
    if (whetherAfterOrBefore === "after" && $(focused)[0].id === "expression_0") {
        whetherAfterOrBefore = "before";
        value = $("#inputExpression")[0].editor.getValue();
        clearInput();
        clickNew = false;
    }

    if (whetherAfterOrBefore === "before")
        element.insertBefore(focused);
    else
        element.insertAfter(focused);

    let editor = addInputEditor(numberOfLines, "", value, "#expression_" + numberOfLines);

    if (clickNew)
        editor.focus();

    numberOfLines++;

    yacas.on_contentsChanged();
}

function insertAfterCurrent() {
    insertElement("after");
}

function insertBeforeCurrent() {
    insertElement("before");
}

function deleteCurrent() {
    let focused = $(":focus").parents("tbody");

    if (focused.length === 0)
        return;

    //Cannot delete last input (expression_0)
    if ($(focused)[0].id === "expression_0")
        return;

    const number = $(focused)[0].id.split("_")[1];
    goDown(number);
    $(focused).remove();

    yacas.on_contentsChanged();
}

function contextHelp() {
    const editor = currentInputCell;
    yacas.help(editor.getValue(), editor.indexFromPos(editor.getCursor()));
}
