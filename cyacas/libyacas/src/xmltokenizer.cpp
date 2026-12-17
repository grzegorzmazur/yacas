#include "yacas/xmltokenizer.h"
#include "yacas/lisperror.h"
#include "yacas/utf8.h"

#include <iostream>
#include <iterator>

namespace {
    // std::isspace is undefined for code points beyond unsigned char
    bool IsAsciiSpace(char32_t c) { return c == ' ' || (c >= '\t' && c <= '\r'); }
}

std::string XmlTokenizer::NextToken(LispInput& aInput)
{
    if (aInput.EndOfStream())
        return "";

    std::string leading_spaces;
    while (IsAsciiSpace(aInput.Peek()))
        leading_spaces.push_back(static_cast<char>(aInput.Next()));

    if (aInput.EndOfStream())
        return "";

    std::string s;

    // the input is decoded into code points; encode them back as UTF-8
    char32_t c = aInput.Next();
    utf8::append(c, std::back_inserter(s));

    if (c == '<') {
        while (c != '>') {
            if (aInput.EndOfStream())
                throw LispErrCommentToEndOfFile();

            c = aInput.Next();

            utf8::append(c, std::back_inserter(s));
        }
    } else {
        while (aInput.Peek() != '<' && !aInput.EndOfStream())
            utf8::append(aInput.Next(), std::back_inserter(s));
        s = leading_spaces + s;
    }

    return s;
}
