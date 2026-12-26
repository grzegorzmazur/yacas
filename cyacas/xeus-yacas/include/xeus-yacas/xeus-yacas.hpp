#ifndef XEUS_YACAS_HPP
#define XEUS_YACAS_HPP

#include <memory>
#include <sstream>
#include <string>

#include <xeus/xinterpreter.hpp>

#include "yacas/yacas.h"

class YacasInterpreter : public xeus::xinterpreter {
public:
    YacasInterpreter(const std::string& scripts_path);
    virtual ~YacasInterpreter() = default;

protected:
    void configure_impl() override;

    void execute_request_impl(send_reply_callback cb,
                              int execution_counter,
                              const std::string& code,
                              xeus::execute_request_config config,
                              nl::json user_expressions) override;

    CYacas& yacas() { return *m_yacas; }

private:
    nl::json complete_request_impl(const std::string& code,
                                   int cursor_pos) override;

    nl::json inspect_request_impl(const std::string& code,
                                  int cursor_pos,
                                  int detail_level) override;

    nl::json is_complete_request_impl(const std::string& code) override;

    nl::json kernel_info_request_impl() override;

    nl::json shutdown_request_impl(bool restart) override;

    nl::json interrupt_request_impl() override;

    nl::json evaluate(int execution_counter,
                      const std::string& code,
                      bool silent);

    nl::json report_error(const std::string& message, bool silent);

    std::string tex_form();

    std::string m_scripts_path;
    std::unique_ptr<std::ostringstream> m_side_effects;
    std::unique_ptr<CYacas> m_yacas;
};

#endif