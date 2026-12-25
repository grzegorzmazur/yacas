#include "mainwindow.h"
#include "cellproxy.h"
#include "pagebridge.h"
#include "preferences_dialog.h"
#include "ui_mainwindow.h"
#include "yacastext.h"

#include <QtCore/QDebug>
#include <QtCore/QDir>
#include <QtCore/QFile>
#include <QtCore/QFileInfo>
#include <QtCore/QJsonArray>
#include <QtCore/QJsonDocument>
#include <QtCore/QJsonObject>
#include <QtCore/QList>
#include <QtCore/QPointer>
#include <QtCore/QSaveFile>
#include <QtCore/QUrl>
#include <QtCore/QUrlQuery>
#include <QtCore/QVariant>

#include <QtGui/QDesktopServices>
#include <QtGui/QScreen>

#include <QtWebChannel/QWebChannel>
#include <QtWebEngineCore/QWebEnginePage>
#include <QtWebEngineCore/QWebEngineSettings>
#include <QtWebEngineWidgets/QWebEngineView>

#include <QtPrintSupport/QPrintDialog>
#include <QtWidgets/QFileDialog>
#include <QtWidgets/QMessageBox>

#include "yacas/yacas_version.h"

MainWindow::MainWindow(Preferences& prefs, QWidget* parent) :
    QMainWindow(parent),
    _prefs(prefs),
    _ui(new Ui::MainWindow),
    _null_stream(&_null_buffer),
    _scripts_path(prefs.get_scripts_path()),
    _yacas_server(nullptr),
    _yacas2tex(nullptr),
    _has_file(false),
    _modified(false),
    _ready(false),
    _close_when_saved(false),
    _fname(QString("Untitled Notebook ") + QString::number(_cntr++))
{
    _ui->setupUi(this);

    _start_yacas();

    const qreal scale =
        QGuiApplication::primaryScreen()->logicalDotsPerInch() / 96.0;

    resize(size() * scale);

    const int icon_size = qRound(16 * scale);
    _ui->toolBar->setIconSize(QSize(icon_size, icon_size));

    _ui->webEngineView->setZoomFactor(scale);

    _update_title();

    loadYacasPage();
    _ui->webEngineView->setAttribute(Qt::WA_AcceptTouchEvents, false);

    // Take what makes no sense for a notebook out of the context menu. The
    // cells would be lost if the page was loaded again.
    for (const QWebEnginePage::WebAction a : {QWebEnginePage::Back,
                                              QWebEnginePage::Forward,
                                              QWebEnginePage::Reload,
                                              QWebEnginePage::SavePage,
                                              QWebEnginePage::ViewSource})
        _ui->webEngineView->pageAction(a)->setVisible(false);

    _ui->webEngineView->addAction(_ui->actionInsert_Before);
    _ui->webEngineView->addAction(_ui->actionInsert_After);
    _ui->webEngineView->addAction(_ui->actionDelete_Current);
    _ui->webEngineView->addAction(_ui->actionCurrent_Symbol_Help);

    _windows.append(this);

    connect(&_prefs,
            &Preferences::changed,
            this,
            &MainWindow::handle_prefs_changed);

#ifdef __APPLE__
    // workaround for a qt bug causing toolbar to be displayed with black
    // background when QWebEngineView is used
    setUnifiedTitleAndToolBarOnMac(false);
#endif
}

MainWindow::~MainWindow()
{
    _windows.removeOne(this);

    delete _yacas_server;
    delete _yacas2tex;
    delete _ui;
}

MainWindow* MainWindow::create(Preferences& prefs)
{
    _check_scripts_path(prefs, nullptr);

    MainWindow* w = new MainWindow(prefs);
    w->setAttribute(Qt::WA_DeleteOnClose);
    w->show();

    return w;
}

void MainWindow::closeEvent(QCloseEvent* event)
{
    if (!_modified) {
        event->accept();
        return;
    }

    const QMessageBox::StandardButton reply = QMessageBox::question(
        this,
        "Save notebook?",
        "Save changes before closing?\n\nYour changes will be lost if you "
        "don't save them.",
        QMessageBox::Save | QMessageBox::Cancel | QMessageBox::Close);

    if (reply == QMessageBox::Close) {
        event->accept();
        return;
    }

    event->ignore();

    if (reply == QMessageBox::Save) {
        // the window closes once the file is written
        _close_when_saved = true;
        on_action_Save_triggered();
    }
}

void MainWindow::loadYacasPage()
{
    QDir resources_dir(_prefs.get_resources_path());
    const QUrl url =
        QUrl::fromLocalFile(resources_dir.absoluteFilePath("yacas_gui.html"));

    QWebChannel* c = new QWebChannel(this);
    c->registerObject("yacas", new PageBridge(*this));
    _ui->webEngineView->page()->setWebChannel(c);

    _ui->webEngineView->load(url);
}

void MainWindow::on_action_New_triggered()
{
    create(_prefs);
}

void MainWindow::on_action_Open_triggered()
{
    const QString fname =
        QFileDialog::getOpenFileName(this,
                                     "Open",
                                     _prefs.get_cwd(),
                                     "Yacas GUI files (*.ygy);;All files (*)");

    if (fname.isEmpty())
        return;

    _prefs.set_cwd(QFileInfo(fname).absolutePath());

    // don't replace another notebook
    if (_modified || _has_file)
        create(_prefs)->open(fname);
    else
        open(fname);
}

void MainWindow::open(const QString& fname)
{
    const std::optional<QByteArray> data = _read(fname);

    if (!data)
        return;

    const QJsonDocument d = QJsonDocument::fromJson(*data);

    if (!d.isArray()) {
        QMessageBox::critical(
            this, "Yacas GUI Error", QString("%1 isn't a notebook").arg(fname));
        return;
    }

    _inputs.clear();
    for (const QJsonValue& v : d.array())
        _inputs.append(v["input"].toString());

    _fname = fname;
    _has_file = true;
    _modified = false;
    _update_title();

    // otherwise on_initComplete() does it
    if (_ready)
        _evaluate_inputs();
}

void MainWindow::_evaluate_inputs()
{
    if (!_inputs.isEmpty()) {
        QJsonArray arguments;
        arguments.append(QJsonArray::fromStringList(_inputs));
        _call_page("openNotebook", arguments);
    }

    _inputs.clear();
}

void MainWindow::_call_page(const QString& function,
                            const QJsonArray& arguments)
{
    // JSON takes care of quotes, line breaks and backslashes
    const QByteArray args =
        QJsonDocument(arguments).toJson(QJsonDocument::Compact);

    _ui->webEngineView->page()->runJavaScript(
        QString("%1(...%2);").arg(function, QString::fromUtf8(args)));
}

void MainWindow::on_action_Save_triggered()
{
    if (!_has_file)
        on_action_Save_As_triggered();
    else
        _save(_fname);
}

void MainWindow::on_action_Save_As_triggered()
{
    const QString fname = _ask_save_name(
        "Save", _fname, "Yacas GUI files (*.ygy);;All files (*)", "ygy");

    if (fname.isEmpty())
        _close_when_saved = false;
    else
        _save(fname);
}

void MainWindow::on_action_Print_triggered()
{
    if (!_printer)
        _printer.reset(new QPrinter);

    if (QPrintDialog(_printer.data(), this).exec() == QDialog::Accepted)
        _ui->webEngineView->print(_printer.data());
}

void MainWindow::on_action_Close_triggered()
{
    close();
}

void MainWindow::on_action_Quit_triggered()
{
    const QList<MainWindow*> windows = _windows;

    // stop if the user cancels, but not at a window that is being saved
    for (MainWindow* w : windows)
        if (!w->close() && !w->_close_when_saved)
            break;
}

void MainWindow::on_actionCu_t_triggered()
{
    _ui->webEngineView->triggerPageAction(QWebEnginePage::Cut);
}

void MainWindow::on_action_Copy_triggered()
{
    _ui->webEngineView->triggerPageAction(QWebEnginePage::Copy);
}

void MainWindow::on_action_Paste_triggered()
{
    _ui->webEngineView->triggerPageAction(QWebEnginePage::Paste);
}

void MainWindow::on_actionPreferences_triggered()
{
    PreferencesDialog(_prefs, this).exec();
}

void MainWindow::on_actionInsert_Before_triggered()
{
    _ui->webEngineView->page()->runJavaScript("insertBeforeCurrent();");
}

void MainWindow::on_action_Previous_triggered()
{
    _ui->webEngineView->page()->runJavaScript("previousCell();");
}

void MainWindow::on_action_Next_triggered()
{
    _ui->webEngineView->page()->runJavaScript("nextCell();");
}

void MainWindow::on_actionInsert_After_triggered()
{
    _ui->webEngineView->page()->runJavaScript("insertAfterCurrent();");
}

void MainWindow::on_actionDelete_Current_triggered()
{
    _ui->webEngineView->page()->runJavaScript("deleteCurrent();");
}

void MainWindow::on_action_Use_triggered()
{
    const QString fname = QFileDialog::getOpenFileName(
        this, "Use", _prefs.get_cwd(), "Yacas scripts (*.ys);;All files (*)");

    if (fname.isEmpty())
        return;

    _prefs.set_cwd(QFileInfo(fname).absolutePath());

    _call_page("calculate", {"Use(" + yacastext::quoted(fname) + ")"});
}

void MainWindow::on_action_Import_triggered()
{
    const QString fname =
        QFileDialog::getOpenFileName(this,
                                     "Import",
                                     _prefs.get_cwd(),
                                     "Yacas scripts (*.ys);;All files (*)");

    if (fname.isEmpty())
        return;

    _prefs.set_cwd(QFileInfo(fname).absolutePath());

    const std::optional<QByteArray> data = _read(fname);

    if (!data)
        return;

    // the editor has only \n
    const QString script = QString::fromUtf8(*data).replace("\r\n", "\n");

    for (const QString& s : yacastext::statements(script))
        _call_page("calculate", {s});
}

void MainWindow::on_action_Export_triggered()
{
    const QString fname = _ask_save_name(
        "Export", "", "Yacas scripts (*.ys);;All files (*)", "ys");

    if (fname.isEmpty())
        return;

    _ui->webEngineView->page()->runJavaScript(
        "getAllInputs();",
        [self = QPointer<MainWindow>(this), fname](const QVariant& v) {
            if (!self || v.typeId() != QMetaType::QVariantList)
                return;

            QByteArray data;
            for (const QString& s : v.toStringList()) {
                const QString code = yacastext::terminated(s);
                if (!code.isEmpty())
                    data += code.toUtf8() + "\n";
            }

            self->_write(fname, data);
        });
}

void MainWindow::on_actionEvaluate_Current_triggered()
{
    _ui->webEngineView->page()->runJavaScript(QString("evaluateCurrent()"));
}

void MainWindow::on_actionEvaluate_All_triggered()
{
    _ui->webEngineView->page()->runJavaScript(QString("evaluateAll()"));
}

void MainWindow::on_action_Stop_triggered()
{
    _yacas_server->cancel();
}

void MainWindow::on_action_Restart_triggered()
{
    const QMessageBox::StandardButton reply = QMessageBox::question(
        this, "Restart", "Restart Yacas?", QMessageBox::Yes | QMessageBox::No);

    if (reply == QMessageBox::Yes) {
        _check_scripts_path(_prefs, this);
        _start_yacas();
    }
}

void MainWindow::on_actionYacas_Manual_triggered()
{
    QDesktopServices::openUrl(QUrl(
        "https://yacas.readthedocs.io/en/latest/reference_manual/index.html"));
}

void MainWindow::on_actionCurrent_Symbol_Help_triggered()
{
    _ui->webEngineView->page()->runJavaScript("contextHelp()");
}

void MainWindow::on_action_About_triggered()
{
    QString about = "Yacas GUI version %1\n"
                    "\n"
                    "Powered by Yacas version %1";

    QMessageBox::about(this, "About Yacas GUI", about.arg(YACAS_VERSION));
}

void MainWindow::handle_engine_busy(bool busy)
{
    _ui->action_Stop->setEnabled(busy);
}

void MainWindow::handle_prefs_changed()
{
    _ui->toolBar->setVisible(_prefs.get_enable_toolbar());
    _ui->webEngineView->settings()->setAttribute(
        QWebEngineSettings::WebGLEnabled, _prefs.get_enable_WebGL());

    // the names of the fonts in the preferences and in MathJax
    static const QMap<QString, QString> fonts = {
        {"TeX", "mathjax-tex"},
        {"STIX", "mathjax-stix2"},
    };

    if (_ready)
        _call_page("changeMathFont",
                   {fonts.value(_prefs.get_math_font(), "mathjax-newcm"),
                    static_cast<int>(_prefs.get_math_font_scale())});

    if (_scripts_path != _prefs.get_scripts_path()) {
        _scripts_path = _prefs.get_scripts_path();
        _start_yacas();
    }
}

void MainWindow::_check_scripts_path(Preferences& prefs, QWidget* parent)
{
    const QString path = prefs.get_scripts_path();

    if (prefs.get_scripts_path_default() ||
        QFile::exists(path + "yacasinit.ys"))
        return;

    QMessageBox::warning(
        parent,
        "Yacas GUI Warning",
        QString("There are no yacas scripts in \"%1\". The default ones are "
                "used instead.")
            .arg(path));

    prefs.set_scripts_path_default(true);
}

void MainWindow::_start_yacas()
{
    delete _yacas_server;
    _yacas_server = nullptr;
    delete _yacas2tex;
    _yacas2tex = nullptr;

    _yacas_server = new YacasServer(_scripts_path);

    connect(_yacas_server,
            &YacasServer::busy,
            this,
            &MainWindow::handle_engine_busy);

    _yacas2tex = new CYacas(_null_stream);
    _yacas2tex->Evaluate("DefaultDirectory(\"" + _scripts_path.toStdString() +
                         "\");");
    _yacas2tex->Evaluate("Load(\"yacasinit.ys\");");
}

void MainWindow::eval(int idx, QString expr)
{
    // deletes itself when it is done
    new CellProxy(_ui->webEngineView->page(),
                  idx,
                  expr,
                  *_yacas_server,
                  *_yacas2tex,
                  this);
}

QStringList MainWindow::complete(QString p)
{
    QStringList hints;

    for (const QString& s : _yacas_server->symbols())
        if (s.startsWith(p))
            hints.push_back(s);

    hints.sort();

    return hints;
}

void MainWindow::help(QString text, int position)
{
    const QString name = yacastext::name_at(text, position);

    if (name.isEmpty()) {
        statusBar()->showMessage("There is no symbol at the cursor", 5000);
        return;
    }

    // the manual can be installed with yacas
    static const QStringList dirs = {
        "../share/doc/yacas/singlehtml",
        "../share/yacas/documentation/singlehtml",
        // in the application on macOS
        "../Resources/documentation/singlehtml",
    };

    const QDir bin_dir(QApplication::applicationDirPath());

    for (const QString& d : dirs) {
        const QFileInfo manual(bin_dir.filePath(d + "/index.html"));
        if (manual.exists()) {
            QUrl url = QUrl::fromLocalFile(manual.canonicalFilePath());
            url.setFragment(name);
            QDesktopServices::openUrl(url);
            return;
        }
    }

    QUrl url("https://yacas.readthedocs.io/en/latest/search.html");
    QUrlQuery query;
    query.addQueryItem("q", name);
    url.setQuery(query);
    QDesktopServices::openUrl(url);
}

void MainWindow::on_contentsChanged()
{
    if (!_modified) {
        _modified = true;
        _update_title();
    }
}

void MainWindow::on_initComplete()
{
    _ready = true;

    handle_prefs_changed();
    _modified = false;
    _update_title();

    _evaluate_inputs();

    emit ready();
}

QString MainWindow::_ask_save_name(const QString& title,
                                   const QString& name,
                                   const QString& filter,
                                   const QString& suffix)
{
    QFileDialog dialog(
        this, title, QDir(_prefs.get_cwd()).absoluteFilePath(name), filter);

    dialog.setAcceptMode(QFileDialog::AcceptSave);
    dialog.setDefaultSuffix(suffix);

    if (dialog.exec() != QDialog::Accepted)
        return "";

    const QString fname = dialog.selectedFiles().constFirst();

    _prefs.set_cwd(QFileInfo(fname).absolutePath());

    return fname;
}

void MainWindow::_save(const QString& fname)
{
    // The page answers later. Nothing is written if it doesn't, so that an
    // existing file isn't lost.
    _ui->webEngineView->page()->runJavaScript(
        "getAllInputs()",
        [self = QPointer<MainWindow>(this), fname](const QVariant& v) {
            if (!self || v.typeId() != QMetaType::QVariantList)
                return;

            const bool close = self->_close_when_saved;
            self->_close_when_saved = false;

            QJsonArray j;
            for (const QVariant& e : v.toList())
                j.push_back(QJsonObject{{"input", e.toString()}});

            if (!self->_write(fname, QJsonDocument(j).toJson()))
                return;

            self->_fname = fname;
            self->_modified = false;
            self->_has_file = true;
            self->_update_title();

            if (close)
                self->close();
        });
}

std::optional<QByteArray> MainWindow::_read(const QString& fname)
{
    QFile f(fname);

    if (f.open(QIODevice::ReadOnly)) {
        const QByteArray data = f.readAll();
        if (f.error() == QFileDevice::NoError)
            return data;
    }

    QMessageBox::critical(
        this,
        "Yacas GUI Error",
        QString("Couldn't read %1: %2").arg(fname, f.errorString()));

    return {};
}

bool MainWindow::_write(const QString& fname, const QByteArray& data)
{
    QSaveFile f(fname);
    f.setDirectWriteFallback(true);

    if (f.open(QIODevice::WriteOnly) && f.write(data) == data.size() &&
        f.commit())
        return true;

    QMessageBox::critical(
        this,
        "Yacas GUI Error",
        QString("Couldn't write %1: %2").arg(fname, f.errorString()));

    return false;
}

void MainWindow::_update_title()
{
    QString title = QFileInfo(_fname).completeBaseName();

    if (_modified)
        title = "*" + title;

    setWindowTitle(title);

    _ui->action_Save->setEnabled(_modified);
}

void MainWindow::copyToClipboard(QString newText)
{
    QClipboard* clipboard = QApplication::clipboard();
    clipboard->setText(newText);
}

QList<MainWindow*> MainWindow::_windows;
unsigned MainWindow::_cntr = 1;
