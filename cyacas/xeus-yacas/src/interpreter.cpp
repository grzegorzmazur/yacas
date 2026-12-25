#include "xeus-yacas/xeus-yacas.hpp"

#include <algorithm>
#include <cctype>
#include <fstream>
#include <functional>
#include <regex>
#include <set>
#include <utility>
#include <vector>

#include <xeus/xhelper.hpp>
#include <xtl/xbase64.hpp>

#include "xeus-yacas/plot.hpp"

#include "yacas/stackguard.h"
#include "yacas/standard.h"
#include "yacas/yacas_version.h"

namespace {
    // Wrap the code in a block, so that a cell can contain many statements.
    // Returns an empty string if there is nothing to evaluate.
    std::string as_block(const std::string& code)
    {
        // length of the code without trailing whitespace and comments
        std::size_t length = 0;

        for (std::size_t i = 0; i < code.size(); ++i) {
            const char c = code[i];

            if (std::isspace(static_cast<unsigned char>(c)))
                continue;

            if (c == '/' && i + 1 < code.size() && code[i + 1] == '/') {
                i = code.find('\n', i);
                if (i == std::string::npos)
                    break;
                continue;
            }

            if (c == '/' && i + 1 < code.size() && code[i + 1] == '*') {
                const std::size_t end = code.find("*/", i + 2);
                if (end == std::string::npos) {
                    // unterminated, let the parser complain
                    length = code.size();
                    break;
                }
                i = end + 1;
                continue;
            }

            if (c == '"')
                for (i += 1; i < code.size() && code[i] != '"'; ++i)
                    if (code[i] == '\\')
                        i += 1;

            length = std::min(i + 1, code.size());
        }

        if (length == 0)
            return "";

        return '[' + code.substr(0, length) +
               (code[length - 1] != ';' ? ";" : "") + ']';
    }

    // Calls a function which does calculations. In the browser, this returns at
    // once.
    void calculate(std::function<void()> function)
    {
#if defined(__EMSCRIPTEN__)
        CallLater(std::move(function));
#else
        function();
#endif
    }
}

YacasInterpreter::YacasInterpreter(const std::string& scripts_path) :
    m_scripts_path(scripts_path)
{
}

void YacasInterpreter::configure_impl()
{
    m_side_effects = std::make_unique<std::ostringstream>();
    m_yacas = std::make_unique<CYacas>(*m_side_effects.get());

    calculate([this] {
        m_yacas->Evaluate(std::string("DefaultDirectory(\"") + m_scripts_path +
                          std::string("\");"));
        m_yacas->Evaluate("Load(\"yacasinit.ys\");");

        // draw plots in the notebook by default, keep the other backends
        // available
        m_yacas->Evaluate(plotly_backend_definition);
    });
}

void YacasInterpreter::execute_request_impl(send_reply_callback cb,
                                            int execution_counter,
                                            const std::string& code,
                                            xeus::execute_request_config config,
                                            nl::json /*user_expressions*/)
{
    calculate([this, cb, execution_counter, code, silent = config.silent] {
        nl::json reply;

        // xeus sends neither a reply nor an idle status if an exception escapes
        // from here, which leaves the frontend waiting forever
        try {
            reply = evaluate(execution_counter, code, silent);
        } catch (const std::exception& e) {
            reply = report_error(e.what(), silent);
        }

        cb(reply);
    });
}

nl::json YacasInterpreter::evaluate(int execution_counter,
                                    const std::string& code,
                                    bool silent)
{
    const std::string code_block = as_block(code);

    if (code_block.empty())
        return xeus::create_successful_reply();

    m_side_effects->str("");
    m_side_effects->clear();

    // drop an interrupt which arrived when nothing was running
    m_yacas->getDefEnv().getEnv().stop_evaluation = false;

    m_yacas->Evaluate(code_block);

    const std::string side_effects{m_side_effects->str()};

    if (!silent && !side_effects.empty())
        publish_stream("stdout", side_effects);

    if (m_yacas->IsError())
        return report_error(m_yacas->Error(), silent);

    if (!silent) {
        nl::json plot = plot_mime_bundle(m_yacas->ResultExpression(),
                                         m_yacas->getDefEnv().getEnv());
        if (!plot.is_null()) {
            publish_execution_result(
                execution_counter, std::move(plot), nl::json::object());
            return xeus::create_successful_reply();
        }
    }

    std::string text_result = m_yacas->Result();
    if (!text_result.empty() && text_result.back() == ';')
        text_result.pop_back();

    // the result is empty if a pretty printer is active, as it has already
    // written its output to the standard output
    if (silent || text_result.empty())
        return xeus::create_successful_reply();

    nl::json pub_data{{"text/plain", text_result}};

    static const std::regex rx("File\\(\"([^\"]+)\", *\"([^\"]+)\"\\)",
                               std::regex_constants::ECMAScript);
    std::smatch m;
    if (std::regex_match(text_result, m, rx)) {
        std::ifstream f(m[1].str(), std::ios_base::in | std::ios_base::binary);
        const std::string content{std::istreambuf_iterator<char>(f),
                                  std::istreambuf_iterator<char>()};
        const std::string mime_type = m[2].str();

        if (content.empty())
            publish_stream("stderr",
                           "File " + m[1].str() +
                               " is missing or empty (plotting requires "
                               "gnuplot)\n");
        else if (mime_type.starts_with("text/") || mime_type == "image/svg+xml")
            pub_data[mime_type] = content;
        else
            pub_data[mime_type] = xtl::base64encode(content);
    } else {
        const std::string tex_result = tex_form();
        if (!tex_result.empty())
            pub_data["text/latex"] = tex_result;
    }

    publish_execution_result(
        execution_counter, std::move(pub_data), nl::json::object());

    return xeus::create_successful_reply();
}

nl::json YacasInterpreter::report_error(const std::string& message, bool silent)
{
    // frontends display only the traceback
    const std::vector<std::string> traceback{message};

    if (!silent)
        publish_execution_error("Error", message, traceback);

    return xeus::create_error_reply("Error", message, traceback);
}

// TeX representation of the last result, or an empty string if there is none.
// Works on the expression itself, as the printed form of a result can not
// always be parsed back. Does not go through CYacas::Evaluate(), which would
// overwrite %.
std::string YacasInterpreter::tex_form()
{
    LispEnvironment& env = m_yacas->getDefEnv().getEnv();
    const LispPtr& result = m_yacas->ResultExpression();

    if (!result)
        return "";

    const auto stack_top = env.iStack.size();
    InputStatus input_status = env.iInputStatus;
    std::string tex;

    try {
        LispPtr hold(LispAtom::New(env, "Hold"));
        hold->Nixed() = result->Copy();
        LispPtr args(LispSubList::New(hold));

        LispPtr tex_result;
        env.iEvalDepth = 0;
        InternalApplyString(
            env, tex_result, env.HashTable().LookUp("\"TeXForm\""), args);

        const LispString* s = tex_result ? tex_result->String() : nullptr;
        if (s && s->size() > 2 && s->front() == '"' && s->back() == '"')
            tex = s->substr(1, s->size() - 2);
    } catch (const LispError&) {
        // no TeX representation, plain text is good enough
        env.iInputStatus.RestoreFrom(input_status);
    }

    env.iStack.resize(stack_top);

    return tex;
}

nl::json YacasInterpreter::complete_request_impl(const std::string& code,
                                                 int cursor)
{
    // the cursor position is given in code points, the code is in UTF-8
    const auto is_continuation = [](char c) { return (c & 0xC0) == 0x80; };

    std::size_t end = 0;
    for (int n = 0; end < code.size() && n < cursor; ++n) {
        end += 1;
        while (end < code.size() && is_continuation(code[end]))
            end += 1;
    }

    const auto is_identifier = [](char c) {
        const unsigned char u = c;
        return u >= 0x80 || std::isalnum(u) || c == '\'';
    };

    std::size_t begin = end;
    while (begin > 0 && is_identifier(code[begin - 1]))
        begin -= 1;

    const std::string prefix = code.substr(begin, end - begin);
    const int start =
        cursor - static_cast<int>(prefix.size() - std::count_if(prefix.begin(),
                                                                prefix.end(),
                                                                is_continuation));

    std::set<std::string> matches;

    const auto add_matches = [&](const auto& symbols) {
        for (const auto& symbol : symbols)
            if (symbol.first->starts_with(prefix))
                matches.insert(*symbol.first);
    };

    if (!prefix.empty()) {
        LispEnvironment& env = m_yacas->getDefEnv().getEnv();

        add_matches(env.PreFix());
        add_matches(env.InFix());
        add_matches(env.PostFix());
        add_matches(env.Bodied());
        add_matches(env.CoreCommands());
        add_matches(env.UserFunctions());
    }

    return xeus::create_complete_reply(matches, start, cursor);
}

nl::json YacasInterpreter::inspect_request_impl(const std::string& /*code*/,
                                                int /*cursor_pos*/,
                                                int /*detail_level*/)
{
    return xeus::create_inspect_reply();
}

nl::json YacasInterpreter::is_complete_request_impl(
    const std::string& /*code*/)
{
    return xeus::create_is_complete_reply("unknown");
}

nl::json YacasInterpreter::kernel_info_request_impl()
{
    const nl::json language_info{{"file_extension", ".ys"},
                                 {"mimetype", "text/x-yacas"},
                                 {"name", "yacas"},
                                 {"version", YACAS_VERSION},
                                 {"codemirror_mode", {{"name", "yacas"}}}};

    const nl::json help_links{
        {{"text", "Yacas Homepage"}, {"url", "http://www.yacas.org"}},
        {{"text", "Yacas Documentation"},
         {"url", "http://yacas.readthedocs.org"}}};

    const nl::json result{{"status", "ok"},
                          {"implementation", "yacas_kernel"},
                          {"implementation_version", YACAS_VERSION},
                          {"language_info", language_info},
                          {"banner", "yacas_kernel " YACAS_VERSION},
                          {"help_links", help_links}};

    return result;
}

nl::json YacasInterpreter::shutdown_request_impl(bool restart)
{
    // This is called from the control thread, possibly while a cell is being
    // evaluated, so the engine must not be destroyed here.
    m_yacas->getDefEnv().getEnv().stop_evaluation = true;
    return xeus::create_shutdown_reply(restart);
}

nl::json YacasInterpreter::interrupt_request_impl()
{
    // called from the control thread
    m_yacas->getDefEnv().getEnv().stop_evaluation = true;
    return xeus::create_interrupt_reply();
}
