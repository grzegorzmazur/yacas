#include <cstdlib>
#include <filesystem>
#include <fstream>
#include <iostream>
#include <memory>
#include <stdexcept>
#include <string>

#include <boost/dll/runtime_symbol_info.hpp>

#include <xeus/xkernel.hpp>
#include <xeus/xkernel_configuration.hpp>

#include <xeus-zmq/xserver_zmq_split.hpp>
#include <xeus-zmq/xzmq_context.hpp>

#include "xeus-yacas/xeus-yacas.hpp"

namespace fs = std::filesystem;

void print_help(const std::string& program_name)
{
    std::cout << "Usage: " << program_name << " [-f] connection_file\n"
              << "       " << program_name
              << " install [--user | --prefix PREFIX]\n";
}

int install(const std::string& prefix)
{
    fs::create_directories(prefix + "/jupyter/kernels/yacas");
    std::ofstream kernel_json_file{prefix + "/jupyter/kernels/yacas/kernel.json"};

    if (kernel_json_file.is_open()) {
        const nl::json kernel_json{{"display_name", "yacas"},
                                   {"argv",
                                    {boost::dll::program_location().string(),
                                     "-f",
                                     "{connection_file}"}},
                                   {"language", "yacas"},
                                   {"interrupt_mode", "message"}};

        kernel_json_file << kernel_json.dump(4) << std::endl;
        return 0;
    } else {
        std::cerr << "Error: could not write kernel.json\n";
        return 1;
    }
}

void run_kernel(const std::string& file_name)
{
    // yacas gets the path in a string, where a backslash is an escape character
    const std::string scripts_path =
        (boost::dll::program_location().parent_path().parent_path() /
         "share/yacas/scripts/")
            .generic_string();

    if (!fs::exists(scripts_path + "yacasinit.ys"))
        throw std::runtime_error("yacas scripts not found in " + scripts_path);

    if (!fs::exists(file_name))
        throw std::runtime_error("connection file " + file_name + " not found");

    const xeus::xconfiguration config{xeus::load_configuration(file_name)};

    std::unique_ptr<xeus::xcontext> context{xeus::make_zmq_context()};

    std::unique_ptr<YacasInterpreter> interpreter{
        std::make_unique<YacasInterpreter>(scripts_path)};

    xeus::xkernel kernel{config,
                         xeus::get_user_name(),
                         std::move(context),
                         std::move(interpreter),
                         xeus::make_xserver_shell_main};

    kernel.start();
}

int run(int argc, char* argv[])
{
    if (argc > 1 &&
        (std::string(argv[1]) == "-h" || std::string(argv[1]) == "--help")) {
        print_help(argv[0]);
        return 0;
    }

    if (argc > 1 && std::string(argv[1]) == "install") {
        std::string prefix{"/usr/share"};

        if (argc > 2) {
            if (std::string(argv[2]) == "--prefix") {
                if (argc > 3) {
                    prefix = argv[3];
                } else {
                    std::cerr << "Error: --prefix requires an argument\n";
                    return 1;
                }
            } else if (std::string(argv[2]) == "--user") {
                const char* home = std::getenv("HOME");
                if (!home) {
                    std::cerr << "Error: HOME is not set\n";
                    return 1;
                }
                prefix = std::string(home) + "/.local/share";
            } else {
                std::cerr << "Error: unknown argument " << argv[2] << "\n";
                return 1;
            }
        }

        return install(prefix);
    }

    if (argc == 2 && argv[1][0] != '-') {
        run_kernel(argv[1]);
    } else if (argc == 3 && std::string(argv[1]) == "-f") {
        run_kernel(argv[2]);
    } else {
        print_help(argv[0]);
        return 1;
    }

    return 0;
}

int main(int argc, char* argv[])
{
    try {
        return run(argc, argv);
    } catch (const std::exception& e) {
        std::cerr << "Error: " << e.what() << "\n";
        return 1;
    }
}
