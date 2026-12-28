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

// value of an environment variable which has to be set
fs::path required_env(const char* name)
{
    const char* value = std::getenv(name);
    if (!value || !*value)
        throw std::runtime_error(std::string(name) + " is not set");
    return value;
}

// where Jupyter looks for the kernels of the user, see jupyter_data_dir() in
// jupyter_core/paths.py
fs::path user_data_dir()
{
    if (const char* dir = std::getenv("JUPYTER_DATA_DIR"); dir && *dir)
        return dir;

#if defined(_WIN32)
    return required_env("APPDATA") / "jupyter";
#elif defined(__APPLE__)
    return required_env("HOME") / "Library/Jupyter";
#else
    if (const char* dir = std::getenv("XDG_DATA_HOME"); dir && *dir)
        return fs::path(dir) / "jupyter";
    return required_env("HOME") / ".local/share/jupyter";
#endif
}

// where Jupyter looks for the kernels of all users
fs::path system_data_dir()
{
#if defined(_WIN32)
    // there is no such directory, Jupyter doesn't trust %PROGRAMDATA%
    return user_data_dir();
#elif defined(__APPLE__)
    // /usr/share can't be written to
    return "/usr/local/share/jupyter";
#else
    return "/usr/share/jupyter";
#endif
}

// path in UTF-8, which paths in Windows are not
std::string to_utf8(const fs::path& path)
{
    const std::u8string s = path.u8string();
    return {s.begin(), s.end()};
}

void install(const fs::path& data_dir)
{
    const fs::path directory = data_dir / "kernels" / "yacas";
    fs::create_directories(directory);

    const nl::json kernel_json{
        {"display_name", "yacas"},
        {"argv",
         {to_utf8(boost::dll::program_location()), "-f", "{connection_file}"}},
        {"language", "yacas"},
        {"interrupt_mode", "message"}};

    std::ofstream kernel_json_file{directory / "kernel.json"};
    kernel_json_file << kernel_json.dump(4) << std::endl;

    if (!kernel_json_file)
        throw std::runtime_error("could not write kernel.json in " +
                                 to_utf8(directory));

    std::cout << "Installed the yacas kernel in " << to_utf8(directory) << "\n";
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
        if (argc == 2) {
            install(system_data_dir());
        } else if (std::string(argv[2]) == "--prefix") {
            if (argc == 3)
                throw std::runtime_error("--prefix requires an argument");
            install(fs::path(argv[3]) / "jupyter");
        } else if (std::string(argv[2]) == "--user") {
            install(user_data_dir());
        } else {
            throw std::runtime_error("unknown argument " +
                                     std::string(argv[2]));
        }

        return 0;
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
