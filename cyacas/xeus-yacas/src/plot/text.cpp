#include "xeus-yacas/plot/text.hpp"

#include <utility>

std::string
plotting::replaced(std::string s, std::string_view from, std::string_view to)
{
    for (std::size_t i = s.find(from); i != std::string::npos;
         i = s.find(from, i + to.size()))
        s.replace(i, from.size(), to);

    return s;
}

std::string plotting::escaped(std::string s)
{
    s = replaced(std::move(s), "&", "&amp;");
    s = replaced(std::move(s), "<", "&lt;");
    return replaced(std::move(s), ">", "&gt;");
}
