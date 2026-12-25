// Tests of the GUI: they open its window, work with the notebook page in it
// and look at the result.

#include "mainwindow.h"
#include "preferences.h"
#include "yacasrequest.h"

#include <QtCore/QElapsedTimer>
#include <QtCore/QJsonArray>
#include <QtCore/QJsonDocument>
#include <QtCore/QStandardPaths>
#include <QtTest/QSignalSpy>
#include <QtTest/QTest>
#include <QtWebEngineWidgets/QWebEngineView>
#include <QtWidgets/QApplication>

#include <memory>

namespace {
    QStringList page_errors;
    QtMessageHandler qtest_message_handler;

    // Qt WebEngine logs the messages of the page in the category "js". MathJax
    // 2 has errors of its own when expressions come before all of its files.
    void message_handler(QtMsgType type,
                         const QMessageLogContext& context,
                         const QString& message)
    {
        if (qstrcmp(context.category, "js") == 0 &&
            message.contains("Uncaught") &&
            !message.contains("reading 'mbase'") &&
            !message.contains("reading 'VARIANT'"))
            page_errors.append(message);

        qtest_message_handler(type, context, message);
    }

    QString quoted(const QString& s)
    {
        const QByteArray a =
            QJsonDocument(QJsonArray{s}).toJson(QJsonDocument::Compact);

        return QString::fromUtf8(a.mid(1, a.size() - 2));
    }
}

class GuiTest : public QObject {
    Q_OBJECT

private slots:
    void initTestCase();
    void init();
    void cleanup();

    void evaluate_data();
    void evaluate();
    void side_effects();
    void plot2d();
    void plot3d();
    void graph();
    void complete();

private:
    // the value of a JavaScript expression in the page
    QVariant js(const QString& code);
    // wait until a JavaScript expression is true
    bool wait_for(const QString& condition, int timeout = 30000);
    // type an expression in the last cell and evaluate it
    void calculate(const QString& expression);
    // a JavaScript expression for the last evaluated cell and its output
    static const QString cell;
    static const QString output;

    std::unique_ptr<Preferences> _prefs;
    std::unique_ptr<MainWindow> _window;
};

const QString GuiTest::cell = "$('#expression_0').prev('tbody')";
const QString GuiTest::output = GuiTest::cell + ".find('.Out div').first()";

QVariant GuiTest::js(const QString& code)
{
    QWebEngineView* view = _window->findChild<QWebEngineView*>("webEngineView");

    auto result = std::make_shared<QVariant>();
    auto done = std::make_shared<bool>(false);

    view->page()->runJavaScript(code, [result, done](const QVariant& v) {
        *result = v;
        *done = true;
    });

    if (!QTest::qWaitFor([done] { return *done; }, 10000))
        qWarning("no answer from the page");

    return *result;
}

bool GuiTest::wait_for(const QString& condition, int timeout)
{
    QElapsedTimer timer;
    timer.start();

    while (!js("Boolean(" + condition + ")").toBool()) {
        if (timer.hasExpired(timeout))
            return false;
        QTest::qWait(50);
    }

    return true;
}

void GuiTest::calculate(const QString& expression)
{
    js("$('#inputExpression')[0].editor.setValue(" + quoted(expression) +
       "); $('#inputExpression')[0].editor.focus(); evaluateCurrent();");
    QVERIFY(wait_for("$('img[src*=progressbar]').length === 0"));
}

void GuiTest::initTestCase()
{
    // Qt Test has installed its own one before
    qtest_message_handler = qInstallMessageHandler(message_handler);
}

void GuiTest::init()
{
    page_errors.clear();

    _prefs = std::make_unique<Preferences>(SCRIPTS_PATH, RESOURCES_PATH);
    _window = std::make_unique<MainWindow>(*_prefs);
    QSignalSpy ready(_window.get(), &MainWindow::ready);
    _window->show();
    QVERIFY(ready.wait(30000));
}

void GuiTest::cleanup()
{
    _window.reset();
    _prefs.reset();

    QCOMPARE(page_errors, QStringList());
}

void GuiTest::evaluate_data()
{
    QTest::addColumn<QString>("input");
    QTest::addColumn<QString>("type");
    QTest::addColumn<QString>("result");

    QTest::newRow("number") << "2+2" << "Expression" << "4";
    QTest::newRow("function") << "D(x)Sin(x)" << "Expression" << "Cos(x)";
    QTest::newRow("matrix")
        << "{{1,2},{3,4}}" << "Expression" << "{{1,2},{3,4}}";
    QTest::newRow("statements") << "a:=2; a^3;" << "Expression" << "8";
    QTest::newRow("error") << "Sin(" << "Error" << "";
}

void GuiTest::evaluate()
{
    QFETCH(QString, input);
    QFETCH(QString, type);
    QFETCH(QString, result);

    calculate(input);

    QVERIFY(js(cell + ".hasClass('" + type + "')").toBool());
    QCOMPARE(
        js(cell + ".find('.InputTextarea')[0].editor.getValue()").toString(),
        input);

    if (type == "Expression") {
        QCOMPARE(js(output + "[0].yacasExpression").toString(), result);
        QVERIFY(wait_for(output + ".find('.MathJax_CHTML').length > 0"));
    } else {
        QVERIFY(js(output + ".text()").toString().contains("closing bracket"));
    }
}

void GuiTest::side_effects()
{
    calculate("Echo(\"one\"); Echo(\"two\"); 3;");

    QCOMPARE(js(cell + ".find('span').filter((i, e) => "
                       "e.innerText.startsWith('one')).length")
                 .toInt(),
             1);
    QCOMPARE(js(output + "[0].yacasExpression").toString(), QString("3"));
}

void GuiTest::plot2d()
{
    calculate("Plot2D({x,x^2},0:2)");

    QVERIFY(js(cell + ".hasClass('Plot2D')").toBool());
    QVERIFY(wait_for(output + ".find('svg').length > 0"));
    QCOMPARE(js(output + "[0].data.length").toInt(), 2);
    QCOMPARE(js(output + "[0].data[1].x.slice(-1)[0]").toDouble(), 2.0);
    QCOMPARE(js(output + "[0].data[1].y.slice(-1)[0]").toDouble(), 4.0);
}

void GuiTest::plot3d()
{
    calculate("Plot3DS(x*y,0:1,0:2)");

    QVERIFY(js(cell + ".hasClass('Plot3D')").toBool());
    QCOMPARE(js(output + "[0].data.length").toInt(), 1);
    QCOMPARE(js("Math.max(..." + output + "[0].data[0].z)").toDouble(), 2.0);
}

void GuiTest::graph()
{
    calculate("Graph({a,b,c},{a->b,b<->c})");

    QVERIFY(js(cell + ".hasClass('Graph')").toBool());
    QVERIFY(wait_for(output + ".find('canvas').length > 0"));
}

void GuiTest::complete()
{
    const QStringList hints = _window->complete("ArcS");

    QVERIFY(hints.contains("ArcSin"));
    for (const QString& s : hints)
        QVERIFY(s.startsWith("ArcS"));
}

int main(int argc, char* argv[])
{
#ifdef Q_OS_LINUX
    if (qEnvironmentVariableIsEmpty("DISPLAY") &&
        qEnvironmentVariableIsEmpty("WAYLAND_DISPLAY") &&
        qEnvironmentVariableIsEmpty("QT_QPA_PLATFORM"))
        qputenv("QT_QPA_PLATFORM", "offscreen");
#endif

    // The sandbox needs rights that containers often don't give. Only our own
    // page is loaded here.
    qputenv("QTWEBENGINE_DISABLE_SANDBOX", "1");

    // Build machines can be without any graphics driver, which makes newer
    // versions of Qt WebEngine abort when they look for one.
    if (qEnvironmentVariableIsEmpty("QTWEBENGINE_CHROMIUM_FLAGS"))
        qputenv("QTWEBENGINE_CHROMIUM_FLAGS", "--disable-gpu");

    QStandardPaths::setTestModeEnabled(true);
    QCoreApplication::setAttribute(Qt::AA_DontUseNativeDialogs);

    QApplication app(argc, argv);

    // keep apart from the settings of the user
    app.setApplicationName("yacas-gui-test");
    app.setOrganizationName("yacas.org");

    qRegisterMetaType<YacasRequest::State>("YacasRequest::State");

    GuiTest test;
    return QTest::qExec(&test, argc, argv);
}

#include "gui_test.moc"
