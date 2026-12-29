#include "mainwindow.h"

#include <QtGui/QPixmap>
#include <QtWidgets/QApplication>
#include <QtWidgets/QMessageBox>
#include <QtWidgets/QSplashScreen>

#include "preferences.h"

int main(int argc, char* argv[])
{
    QApplication app(argc, argv);

    try {
        app.setApplicationName("yacas-gui");
        app.setApplicationDisplayName("Yacas GUI");
        app.setOrganizationName("yacas.org");
        app.setOrganizationDomain("yacas.org");

#ifndef _WIN32
        app.setAttribute(Qt::AA_DontShowIconsInMenus);
#endif

        Preferences prefs(app);

        // shown while yacas loads its scripts
        QSplashScreen splash(QPixmap(":/resources/img/splash.png"));
#ifndef __APPLE__
        splash.show();
        app.processEvents();
#endif

        splash.finish(MainWindow::create(prefs));

        return app.exec();
    } catch (const std::exception& e) {
        QMessageBox::critical(nullptr, "Yacas GUI Error", e.what());
        return 1;
    } catch (...) {
        QMessageBox::critical(nullptr, "Yacas GUI Error", "Unknown error");
        return 1;
    }

    return 0;
}
