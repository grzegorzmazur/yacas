#include "cellproxy.h"

#include <QtCore/QJsonDocument>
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

    // The series of a plot, function({series,...},{{"option",value},...}).
    // Each series is a list of points. The names are in one of the options.
    std::optional<QVariantList> plot_data(const QString& result,
                                          const QString& function,
                                          const QString& name_option)
    {
        const auto args = yacastext::arguments(result, function);
        if (!args || args->size() != 2)
            return {};

        const auto series = yacastext::list_items(args->at(0));
        const auto options = yacastext::list_items(args->at(1));
        if (!series || !options)
            return {};

        QStringList names;
        for (const QString& o : *options) {
            const auto option = yacastext::list_items(o);
            if (option && option->size() == 2 && option->at(0) == name_option)
                names = yacastext::list_items(option->at(1))
                            .value_or(QStringList(option->at(1)));
        }

        QVariantList data;
        for (qsizetype i = 0; i < series->size(); ++i) {
            const auto points = yacastext::list_items(series->at(i));
            if (!points)
                return {};

            QVariantList values;
            for (const QString& p : *points) {
                const auto coordinates = yacastext::list_items(p);
                if (!coordinates)
                    return {};

                QVariantList point;
                for (const QString& c : *coordinates) {
                    // Infinity and Undefined give null, a gap in the plot
                    bool ok;
                    const double x = c.toDouble(&ok);
                    point.append(ok ? QVariant(x) : QVariant());
                }
                values.append(QVariant(point));
            }

            QString name = names.value(i);
            if (name.size() >= 2 && name.startsWith("\"") &&
                name.endsWith("\""))
                name = name.sliced(1, name.size() - 2);

            data.append(
                QVariantMap{{"label", name.trimmed()}, {"data", values}});
        }

        return data;
    }

    // the vertices and edges of Graph({a,b,...},{a->b,b<->c,...})
    std::optional<QVariantMap> graph_data(const QString& result)
    {
        const auto args = yacastext::arguments(result, "Graph");
        if (!args || args->size() != 2)
            return {};

        const auto vertices = yacastext::list_items(args->at(0));
        const auto edges = yacastext::list_items(args->at(1));
        if (!vertices || vertices->isEmpty() || !edges)
            return {};

        QVariantList data;
        for (const QString& e : *edges) {
            // an edge can be the first item of a list
            const QString edge =
                yacastext::list_items(e).value_or(QStringList(e)).value(0);

            const auto two_way = yacastext::operands(edge, "<->");
            const auto ends =
                two_way ? two_way : yacastext::operands(edge, "->");
            if (!ends || !vertices->contains(ends->first) ||
                !vertices->contains(ends->second))
                return {};

            data.append(
                QVariantMap{{"from", vertices->indexOf(ends->first) + 1},
                            {"to", vertices->indexOf(ends->second) + 1},
                            {"bi", two_way.has_value()}});
        }

        return QVariantMap{{"graph_vertices", *vertices},
                           {"graph_edges", data}};
    }

    QVariantMap expression_data(CYacas& yacas, const QString& result)
    {
        QVariantMap data{{"expression", result}};

        const QString tex = tex_code(yacas, result);
        if (!tex.isEmpty())
            data["tex_code"] = tex;

        const bool is_vector = holds(yacas, "IsVector", result);
        const bool is_matrix = holds(yacas, "IsMatrix", result);

        QString type = "function";

        if (holds(yacas, "IsNumber", result))
            type = "number";
        else if (!is_vector && !is_matrix && holds(yacas, "IsConstant", result))
            type = "constant";
        else if (is_vector)
            type = "vector";
        else if (holds(yacas, "IsSquareMatrix", result))
            type = "square_matrix";
        else if (is_matrix)
            type = "matrix";

        data["expression_type"] = type;
        data["variables"] = variables(yacas, result);

        return data;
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
    if (state != YacasRequest::READY)
        return;

    const QString result = _request->result().trimmed();

    QVariantMap answer;

    if (_request->result_type() == YacasRequest::ERROR) {
        answer["type"] = "Error";
        answer["error_message"] = result;
    } else if (const auto plot2d =
                   plot_data(result, "Yagy'Plot2D'Data", "\"yname\"")) {
        answer["type"] = "Plot2D";
        answer["plot2d_data"] = *plot2d;
    } else if (const auto plot3d =
                   plot_data(result, "Yagy'Plot3DS'Data", "\"zname\"")) {
        answer["type"] = "Plot3D";
        answer["plot3d_data"] = *plot3d;
    } else if (const auto graph = graph_data(result)) {
        answer = *graph;
        answer["type"] = "Graph";
    } else {
        answer = expression_data(_yacas2tex, result);
        answer["type"] = "Expression";
    }

    answer["idx"] = _idx;
    answer["input"] = _expr;

    if (!_request->side_effects().isEmpty())
        answer["side_effects"] = _request->side_effects();

    _page->runJavaScript(
        "printResults(" +
        QString::fromUtf8(QJsonDocument::fromVariant(answer).toJson()) + ");");

    deleteLater();
}
