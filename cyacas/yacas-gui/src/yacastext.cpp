#include "yacastext.h"

#include <QtCore/QStringView>

namespace {
    enum class TokenType { SPACE, COMMENT, STRING, OPERATOR, OTHER };

    struct Token {
        TokenType type;
        qsizetype end;
    };

    bool is_operator_char(QChar c)
    {
        return QStringView(u"~`!@#$^&*-=+:<>?/\\|").contains(c);
    }

    // the token that starts at position i, as in LispTokenizer::NextToken()
    Token next_token(QStringView s, qsizetype i)
    {
        const qsizetype n = s.size();

        const auto after = [&](QStringView what, qsizetype from) {
            const qsizetype p = s.indexOf(what, from);
            return p == -1 ? n : p + what.size();
        };

        if (s[i].isSpace())
            return {TokenType::SPACE, i + 1};

        if (s.sliced(i).startsWith(u"/*"))
            return {TokenType::COMMENT, after(u"*/", i + 2)};

        if (s.sliced(i).startsWith(u"//"))
            return {TokenType::COMMENT, after(u"\n", i + 2)};

        if (s[i] == u'"') {
            qsizetype p = i + 1;
            while (p < n && s[p] != u'"')
                p += s[p] == u'\\' ? 2 : 1;
            return {TokenType::STRING, qMin(p + 1, n)};
        }

        if (is_operator_char(s[i])) {
            qsizetype p = i + 1;
            while (p < n && is_operator_char(s[p]))
                p += 1;
            return {TokenType::OPERATOR, p};
        }

        return {TokenType::OTHER, i + 1};
    }

    bool is_blank(const Token& t)
    {
        return t.type == TokenType::SPACE || t.type == TokenType::COMMENT;
    }

    // what the token does to the depth of the brackets
    int bracket(QStringView s, qsizetype i, const Token& t)
    {
        if (t.type != TokenType::OTHER)
            return 0;
        if (QStringView(u"([{").contains(s[i]))
            return 1;
        if (QStringView(u")]}").contains(s[i]))
            return -1;
        return 0;
    }

    // the parts of a text in brackets, separated by commas
    std::optional<QStringList> bracketed_items(QStringView s)
    {
        QStringList items;
        int depth = 0;
        qsizetype start = 1;

        for (qsizetype i = 0; i < s.size();) {
            const Token t = next_token(s, i);

            depth += bracket(s, i, t);

            if (depth == 0) {
                // the first bracket is closed too early
                if (t.end != s.size())
                    return {};

                const QStringView last = s.sliced(start, i - start).trimmed();
                if (!items.isEmpty() || !last.isEmpty())
                    items.append(last.toString());

                return items;
            }

            if (depth == 1 && t.type == TokenType::OTHER && s[i] == u',') {
                items.append(s.sliced(start, i - start).trimmed().toString());
                start = t.end;
            }

            i = t.end;
        }

        return {};
    }
}

QString yacastext::terminated(const QString& code)
{
    // the end of the last token
    qsizetype last = 0;

    for (qsizetype i = 0; i < code.size();) {
        const Token t = next_token(code, i);
        if (!is_blank(t))
            last = t.end;
        i = t.end;
    }

    if (last == 0)
        return "";

    if (code[last - 1] == u';')
        return code;

    return code.left(last) + ";" + code.mid(last);
}

QString yacastext::name_at(const QString& code, qsizetype position)
{
    const auto in_name = [&code](qsizetype i) {
        return i >= 0 && i < code.size() &&
               (code[i].isLetterOrNumber() || code[i] == u'\'');
    };

    qsizetype begin = position;
    while (in_name(begin - 1))
        begin -= 1;

    qsizetype end = position;
    while (in_name(end))
        end += 1;

    // 2x is a number and a name
    while (begin < end && code[begin].isDigit())
        begin += 1;

    return begin < end ? code.sliced(begin, end - begin) : QString();
}

QStringList yacastext::statements(const QString& script)
{
    QStringList list;
    int depth = 0;
    qsizetype start = 0;

    const auto append = [&](qsizetype end) {
        const QString s = script.sliced(start, end - start).trimmed();
        if (!terminated(s).isEmpty())
            list.append(s);
    };

    for (qsizetype i = 0; i < script.size();) {
        const Token t = next_token(script, i);

        depth += bracket(script, i, t);

        if (depth <= 0 && t.type == TokenType::OTHER && script[i] == u';') {
            append(i);
            start = t.end;
        }

        i = t.end;
    }

    append(script.size());

    return list;
}

QString yacastext::quoted(const QString& text)
{
    QString s = text;
    return "\"" + s.replace("\\", "\\\\").replace("\"", "\\\"") + "\"";
}

std::optional<QStringList> yacastext::list_items(const QString& expr)
{
    if (!expr.startsWith("{"))
        return {};

    return bracketed_items(expr);
}

std::optional<QStringList> yacastext::arguments(const QString& expr,
                                                const QString& function)
{
    if (!expr.startsWith(function + "("))
        return {};

    return bracketed_items(QStringView(expr).sliced(function.size()));
}

std::optional<std::pair<QString, QString>>
yacastext::operands(const QString& expr, const QString& op)
{
    int depth = 0;

    for (qsizetype i = 0; i < expr.size();) {
        const Token t = next_token(expr, i);

        depth += bracket(expr, i, t);

        if (depth == 0 && t.type == TokenType::OPERATOR &&
            QStringView(expr).sliced(i, t.end - i) == op)
            return std::pair(expr.left(i).trimmed(), expr.mid(t.end).trimmed());

        i = t.end;
    }

    return {};
}
