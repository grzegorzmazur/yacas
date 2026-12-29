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
