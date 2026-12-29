#include "mainwindow.h"
#include "cellproxy.h"
#include "pagebridge.h"
#include "preferences_dialog.h"
#include "ui_mainwindow.h"

#include <QtCore/QDebug>
#include <QtCore/QDir>
#include <QtCore/QFile>
#include <QtCore/QFileInfo>
#include <QtCore/QJsonArray>
#include <QtCore/QJsonDocument>
#include <QtCore/QJsonObject>
#include <QtCore/QList>
#include <QtCore/QPointer>
#include <QtCore/QRegularExpression>
#include <QtCore/QSaveFile>
#include <QtCore/QUrl>
#include <QtCore/QVariant>

#include <QtGui/QDesktopServices>
#include <QtGui/QScreen>

#include <QtWebChannel/QWebChannel>
#include <QtWebEngineCore/QWebEnginePage>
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
    _yacas2tex(new CYacas(_null_stream)),
    _has_file(false),
    _modified(false),
    _close_when_saved(false),
    _fname(QString("Untitled Notebook ") + QString::number(_cntr++))
{
    _yacas_server = new YacasServer(_scripts_path);

    connect(_yacas_server,
            &YacasServer::busy,
            this,
            &MainWindow::handle_engine_busy);

    _yacas2tex->Evaluate(((std::string("DefaultDirectory(\"") +
                           _scripts_path.toStdString() + "\");")));
    _yacas2tex->Evaluate("Load(\"yacasinit.ys\");");

    _ui->setupUi(this);

    const qreal scale =
        QGuiApplication::primaryScreen()->logicalDotsPerInch() / 96.0;

    resize(size() * scale);

    const int icon_size = qRound(16 * scale);
    _ui->toolBar->setIconSize(QSize(icon_size, icon_size));

    _ui->webEngineView->setZoomFactor(scale);

    _update_title();

    loadYacasPage();
    _ui->webEngineView->setAttribute(Qt::WA_AcceptTouchEvents, false);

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
    MainWindow* w = new MainWindow(_prefs);
    w->show();
}

void MainWindow::on_action_Open_triggered()
{
    QString fname = QFileDialog::getOpenFileName(
        this, "Open", _prefs.get_cwd(), "Yagy files (*.ygy);;All files (*)");

    if (fname.length() == 0)
        return;

    QFile f(fname);

    if (!f.open(QIODevice::ReadOnly)) {
        qWarning("Couldn't open file for loading.");
        return;
    }

    QByteArray data = f.readAll();

    loadYacasPage();

    foreach (const QJsonValue& v, QJsonDocument::fromJson(data).array())
        _ui->webEngineView->page()->runJavaScript(
            QString("calculate(\"") +
            v.toObject()["input"].toString().replace("\"", "\\\"") +
            QString("\");"));

    _fname = fname;
    _modified = false;
    _has_file = true;
    _update_title();

    _prefs.set_cwd(QFileInfo(f).canonicalPath());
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
    foreach (MainWindow* w, _windows)
        w->close();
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
    QString fname = QFileDialog::getOpenFileName(
        this, "Open", "", "Yacas scripts (*.ys);;All files (*)");

    if (fname.length() == 0)
        return;

    QFile f(fname);

    if (!f.open(QIODevice::ReadOnly)) {
        qWarning("Couldn't open file for loading.");
        return;
    }

    _ui->webEngineView->page()->runJavaScript(QString("calculate('Use(\"") +
                                              fname + "\")');");
}

void MainWindow::on_action_Import_triggered()
{
    QString fname = QFileDialog::getOpenFileName(
        this, "Open", "", "Yacas scripts (*.ys);;All files (*)");

    if (fname.length() == 0)
        return;

    QFile f(fname);

    if (!f.open(QIODevice::ReadOnly)) {
        qWarning("Couldn't open file for loading.");
        return;
    }

    QString data = f.readAll();

    QList<QString> l;

    QString s;
    bool in_string = false;
    int level = 0;
    for (QString::const_iterator i = data.begin(); i != data.end(); ++i) {

        if (in_string) {
            s.push_back(*i);
            if (*i == '"')
                in_string = false;
            continue;
        }

        if (*i == '"') {
            s.push_back(*i);
            in_string = true;
            continue;
        }

        if (*i == '[') {
            s.push_back(*i);
            level += 1;
            continue;
        }

        if (*i == ']') {
            s.push_back(*i);
            level -= 1;
            continue;
        }

        if (*i == '\n' && s.isEmpty())
            continue;

        if (*i == ';' && level == 0) {
            l.push_back(s);
            s.clear();
            continue;
        }

        if (*i == '\n') {
            s.push_back("\\n");
            continue;
        }

        s.push_back(*i);
    }

    foreach (const QString& s, l)
        _ui->webEngineView->page()->runJavaScript(QString("calculate('") + s +
                                                  "');");
}

void MainWindow::on_action_Export_triggered()
{
    const QString fname = _ask_save_name(
        "Export", "", "Yacas scripts (*.ys);;All files (*)", "ys");

    if (fname.isEmpty())
        return;

    _ui->webEngineView->page()->runJavaScript(
        "exportScript();",
        [self = QPointer<MainWindow>(this), fname](const QVariant& v) {
            if (!self || v.typeId() != QMetaType::QVariantList)
                return;

            QByteArray data;
            for (const QString& s : v.toStringList())
                data += s.toUtf8() + "\n";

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
        delete _yacas_server;
        _yacas_server = new YacasServer(_scripts_path);
    }
}

void MainWindow::on_actionYacas_Manual_triggered()
{
    QDesktopServices::openUrl(QUrl(
        "http://yacas.readthedocs.org/en/latest/reference_manual/index.html"));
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
    _ui->webEngineView->page()->runJavaScript(
        QString("changeMathJaxScale(%1)").arg(_prefs.get_math_font_scale()));
    QString font = _prefs.get_math_font();
    if (font == "Default")
        font = "TeX";
    _ui->webEngineView->page()->runJavaScript(
        QString("changeMathJaxFont(\"%1\")").arg(font));

    if (_scripts_path != _prefs.get_scripts_path()) {
        _scripts_path = _prefs.get_scripts_path();
        delete _yacas_server;
        _yacas_server = new YacasServer(_scripts_path);
        delete _yacas2tex;
        _yacas2tex = new CYacas(_null_stream);
        _yacas2tex->Evaluate(((std::string("DefaultDirectory(\"") +
                               _scripts_path.toStdString() + "\");"))
                                 .c_str());
        _yacas2tex->Evaluate("Load(\"yacasinit.ys\");");
    }
}

void MainWindow::eval(int idx, QString expr)
{
    new CellProxy(
        _ui->webEngineView->page(), idx, expr, *_yacas_server, *_yacas2tex);

    if (!_modified) {
        _modified = true;
        _update_title();
    }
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

void MainWindow::help(QString s, int cp)
{
    if (s.length() == 0)
        return;

    if (cp >= s.length())
        cp = s.length() - 1;

    static const QRegularExpression non_word_rx("[^a-zA-Z']");

    qsizetype b = s.lastIndexOf(non_word_rx, cp);
    if (b == cp && cp > 0)
        b = s.lastIndexOf(non_word_rx, cp - 1);

    if (b == -1)
        b = 0;

    static const QRegularExpression word_rx("[a-zA-Z']+");

    const QRegularExpressionMatch word = word_rx.match(s, b);

    if (!word.hasMatch())
        return;

    const QString key = word.captured(0);

    QDir doc_dir(QApplication::applicationDirPath());
#ifdef __APPLE__
    doc_dir.cd("../SharedFrameworks/yacas.framework/Versions/Current/Resources/"
               "documentation/singlehtml");
#else
    doc_dir.cd("../share/yacas/documentation/singlehtml");
#endif

    const QString ref = QString("file://") + doc_dir.canonicalPath() +
                        QString("/index.html#") + key;

    QDesktopServices::openUrl(QUrl(ref));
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
    handle_prefs_changed();
    _modified = false;
    _update_title();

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
    QString title = QFileInfo(_fname).baseName();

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
