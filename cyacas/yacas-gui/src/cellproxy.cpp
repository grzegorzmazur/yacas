#include "cellproxy.h"

#include <QtCore/QJsonDocument>
#include <QtCore/QRegularExpression>
#include <QtCore/QVariant>

#include "yacastext.h"

namespace {
    // The input as one expression
    QString as_block(const QString& input)
    {
        const QString code = yacastext::terminated(input);

        if (code.isEmpty())
            return "True";

        // the line break ends a comment
        return "[" + code + (code.contains("//") ? "\n]" : "]");
    }

    // the TeX code for an expression, empty if there is none
    QString tex_code(CYacas& yacas, const QString& expr)
    {
        // TeX would drop the spaces in a string, and treat characters like
        // _ and # as commands
        if (expr.startsWith("\"") && expr.indexOf("\"", 1) == expr.size() - 1)
            return "";

        // operators defined by the user are unknown here
        yacas.Evaluate(("TeXForm(Hold(" + expr + "));").toStdString());
        if (yacas.IsError())
            return "";

        // "$...$";
        const QString result = QString::fromStdString(yacas.Result()).trimmed();
        if (!result.startsWith("\"$") || !result.endsWith("$\";"))
            return "";

        return result.mid(2, result.size() - 5);
    }

    bool holds(CYacas& yacas, const QString& predicate, const QString& expr)
    {
        yacas.Evaluate((predicate + "(Hold(" + expr + "));").toStdString());
        return !yacas.IsError() && yacas.Result() == "True;";
    }

    QStringList variables(CYacas& yacas, const QString& expr)
    {
        yacas.Evaluate(("VarList(Hold(" + expr + "));").toStdString());
        if (yacas.IsError())
            return {};

        // {...};
        const QString result = QString::fromStdString(yacas.Result()).trimmed();
        return result.mid(1, result.size() - 3).split(",", Qt::SkipEmptyParts);
    }
}

CellProxy::CellProxy(QWebEnginePage* page,
                     int idx,
                     QString expr,
                     YacasServer& yacas_server,
                     CYacas& yacas2tex,
                     QObject* parent) :
    QObject(parent),
    _page(page),
    _idx(idx),
    _expr(expr),
    _yacas_server(yacas_server),
    _yacas2tex(yacas2tex),
    _request(new YacasRequest(as_block(expr)))
{
    connect(_request,
            SIGNAL(state_changed(YacasRequest::State)),
            this,
            SLOT(on_request_state_changed(YacasRequest::State)));
    _yacas_server.submit(_request);
}

CellProxy::~CellProxy()
{
    delete _request;
}

void CellProxy::on_request_state_changed(YacasRequest::State state)
{
    if (state == YacasRequest::READY) {
        QVariantMap evaluation_result;
        evaluation_result["idx"] = _idx;
        evaluation_result["input"] = _expr;

        if (!_request->side_effects().isEmpty())
            evaluation_result["side_effects"] = _request->side_effects();

        switch (_request->result_type()) {
        case YacasRequest::EXPRESSION: {
            const QString result = _request->result().trimmed();
            evaluation_result["type"] = "Expression";
            evaluation_result["expression"] = result;

            const QString tex = tex_code(_yacas2tex, result);
            if (!tex.isEmpty())
                evaluation_result["tex_code"] = tex;

            const bool is_vector = holds(_yacas2tex, "IsVector", result);
            const bool is_matrix = holds(_yacas2tex, "IsMatrix", result);

            QString expression_type = "function";

            if (holds(_yacas2tex, "IsNumber", result))
                expression_type = "number";
            else if (!is_vector && !is_matrix &&
                     holds(_yacas2tex, "IsConstant", result))
                expression_type = "constant";
            else if (is_vector)
                expression_type = "vector";
            else if (holds(_yacas2tex, "IsSquareMatrix", result))
                expression_type = "square_matrix";
            else if (is_matrix)
                expression_type = "matrix";

            evaluation_result["expression_type"] = expression_type;
            evaluation_result["variables"] = variables(_yacas2tex, result);

            break;
        }
        case YacasRequest::PLOT2D: {

            QList<QVariant> data;

            const QString result = _request->result().trimmed();
            QStringList parts = result.split("}},{{");

            QString options_string = parts.takeLast().trimmed();
            options_string.truncate(options_string.length() - 2);

            const QRegularExpression dict_entry_rx("^(\"[^\"]+\"),(.+)$");
            const QRegularExpression split_string_list_rx(
                "\",(?=(?:[^\\\"\"]*\\\"\"[^\\\"\"]*"
                "\\\"\")*(?![^\\\"\"]*\\\"\"))\"");

            QStringList labels;

            foreach (QString os, options_string.split("},{")) {

                const QRegularExpressionMatch dict_entry =
                    dict_entry_rx.match(os);

                if (dict_entry.captured(1) == "\"yname\"") {
                    QString s = dict_entry.captured(2);
                    s.remove(0, 2);
                    s.chop(2);
                    labels = s.split(split_string_list_rx);
                }
            }

            parts = parts.replaceInStrings("{{{", "");
            parts = parts.replaceInStrings("}}}", "");

            for (int i = 0; i < parts.size(); ++i) {

                QList<QVariant> partial_data;

                foreach (const QString& ss, parts[i].split("},{")) {
                    QList<QVariant> p;
                    foreach (QString s, ss.split(",")) {
                        p.append(
                            s.replace("{", "").replace("}", "").toDouble());
                    }
                    partial_data.append(QVariant(p));
                }

                QVariantMap data_entry;
                data_entry["label"] = labels[i];
                data_entry["data"] = partial_data;
                data.append(data_entry);
            }

            evaluation_result["type"] = "Plot2D";
            evaluation_result["plot2d_data"] = data;

            break;
        }
        case YacasRequest::PLOT3D: {
            QList<QVariant> data;

            const QString result = _request->result().trimmed();

            QStringList parts = result.split("}},{{");

            QString options_string = parts.takeLast().trimmed();
            options_string.truncate(options_string.length() - 2);

            const QRegularExpression dict_entry_rx("^(\"[^\"]+\"),(.+)$");
            const QRegularExpression split_string_list_rx(
                "\",(?=(?:[^\\\"\"]*\\\"\"[^\\\"\"]*"
                "\\\"\")*(?![^\\\"\"]*\\\"\"))\"");

            QStringList labels;

            foreach (QString os, options_string.split("},{")) {
                const QRegularExpressionMatch dict_entry =
                    dict_entry_rx.match(os);

                if (dict_entry.captured(1) == "\"zname\"") {
                    QString s = dict_entry.captured(2);
                    s.remove(0, 2);
                    s.chop(2);
                    labels = s.split(split_string_list_rx);
                }
            }

            parts = parts.replaceInStrings("{{{", "");
            parts = parts.replaceInStrings("}}}", "");

            for (int i = 0; i < parts.size(); ++i) {

                QList<QVariant> partial_data;

                foreach (const QString& ss, parts[i].split("},{")) {
                    QList<QVariant> p;
                    foreach (QString s, ss.split(",")) {
                        p.append(
                            s.replace("{", "").replace("}", "").toDouble());
                    }
                    partial_data.append(QVariant(p));
                }

                QVariantMap data_entry;
                data_entry["label"] = labels[i];
                data_entry["data"] = partial_data;
                data.append(data_entry);
            }

            evaluation_result["type"] = "Plot3D";
            evaluation_result["plot3d_data"] = data;

            break;
        }

        case YacasRequest::GRAPH: {
            evaluation_result["type"] = "Graph";
            const QString result = _request->result().trimmed();
            QStringList parts = result.split("},{");
            const QStringList vertices = parts[0].replace("{", "").split(",");
            QVariantList edges;
            foreach (QString es, parts[1].replace("}", "").split(",")) {
                bool bi = true;
                QStringList ft = es.split("<->");
                if (ft.length() == 1) {
                    ft = es.split("->");
                    bi = false;
                }
                QVariantMap edge;
                edge["from"] = vertices.indexOf(ft[0]) + 1;
                edge["to"] = vertices.indexOf(ft[1]) + 1;
                edge["bi"] = bi;

                edges.append(edge);
            }

            evaluation_result["graph_vertices"] = vertices;
            evaluation_result["graph_edges"] = edges;

            break;
        }

        case YacasRequest::ERROR: {
            evaluation_result["type"] = "Error";
            evaluation_result["error_message"] = _request->result().trimmed();

            break;
        }
        }

        _page->runJavaScript(
            QString("printResults(") +
            (QJsonDocument::fromVariant(evaluation_result)).toJson() + ");");

        deleteLater();
    }
}
