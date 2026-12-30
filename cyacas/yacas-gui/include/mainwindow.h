#ifndef MAINWINDOW_H
#define MAINWINDOW_H

#include <QtCore/QJsonArray>
#include <QtCore/QMap>
#include <QtCore/QStringList>
#include <QtCore/QVariant>

#include <QtGui/QCloseEvent>
#include <QtGui/QClipboard>

#include <QtWidgets/QMainWindow>

#include <QtPrintSupport/QPrinter>

#include <optional>

#include "yacasserver.h"
#include "yacas/yacas.h"

#include "preferences.h"

namespace Ui {
    class MainWindow;
}

class MainWindow : public QMainWindow {
    Q_OBJECT
public:
    explicit MainWindow(Preferences& prefs, QWidget* parent = 0);
    ~MainWindow();

    // Open a new window. It is deleted when it is closed.
    static MainWindow* create(Preferences& prefs);

    // open a notebook in this window
    void open(const QString& fname);

    // called by the page through PageBridge
    QStringList complete(QString);
    void eval(int idx, QString expr);
    void help(QString text, int position);
    void copyToClipboard( QString newText );
    
    void on_initComplete();
    void on_contentsChanged();

signals:
    // the page is loaded, and expressions can be evaluated
    void ready();

protected:
    void closeEvent(QCloseEvent*);
    
    void loadYacasPage();

private slots:
    void on_action_New_triggered();
    void on_action_Open_triggered();
    void on_action_Save_triggered();
    void on_action_Save_As_triggered();
    void on_action_Print_triggered();
    void on_action_Close_triggered();
    void on_action_Quit_triggered();

    void on_actionCu_t_triggered();
    void on_action_Copy_triggered();
    void on_action_Paste_triggered();
    void on_actionPreferences_triggered();
    
    void on_action_Next_triggered();
    void on_action_Previous_triggered();
    void on_actionInsert_Before_triggered();
    void on_actionInsert_After_triggered();
    void on_actionDelete_Current_triggered();
    
    void on_action_Use_triggered();
    void on_action_Import_triggered();
    void on_action_Export_triggered();

    void on_actionEvaluate_Current_triggered();
    void on_actionEvaluate_All_triggered();
    void on_action_Stop_triggered();
    void on_action_Restart_triggered();

    void on_actionYacas_Manual_triggered();
    void on_actionCurrent_Symbol_Help_triggered();
    void on_action_About_triggered();

    void handle_engine_busy(bool);
    void handle_prefs_changed();
        
private:
    // use the default scripts if there are none in the directory chosen by
    // the user
    static void _check_scripts_path(Preferences& prefs, QWidget* parent);
    // start yacas, or start it again
    void _start_yacas();
    // ask for a name of a file to write, "" if the user cancels
    QString _ask_save_name(const QString& title,
                           const QString& name,
                           const QString& filter,
                           const QString& suffix);
    void _save(const QString& fname);
    // these two show a message if they fail
    std::optional<QByteArray> _read(const QString& fname);
    bool _write(const QString& fname, const QByteArray& data);
    // call a JavaScript function of the page
    void _call_page(const QString& function, const QJsonArray& arguments);
    void _evaluate_inputs();
    void _update_title();

    Preferences& _prefs;
    
    Ui::MainWindow* _ui;

    class NullBuffer: public std::streambuf {
    public:
        int overflow(int c) { return c; }
    };

    NullBuffer _null_buffer;
    std::ostream _null_stream;

    QString _scripts_path;
    
    YacasServer* _yacas_server;
    CYacas* _yacas2tex;

    QScopedPointer<QPrinter> _printer;

    bool _has_file;
    bool _modified;
    // the page is loaded
    bool _ready;
    // the notebook to open once it is
    QStringList _inputs;
    bool _close_when_saved;
    QString _fname;
    
    QString _to_complete;
    
    static QList<MainWindow*> _windows;
    static unsigned _cntr;
};

#endif // MAINWINDOW_H
