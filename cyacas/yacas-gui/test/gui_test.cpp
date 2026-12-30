// Tests of the GUI: they open its window, work with the notebook page in it
// and look at the result.

#include "mainwindow.h"
#include "preferences.h"
#include "yacastext.h"

#include <QtCore/QElapsedTimer>
#include <QtCore/QJsonArray>
#include <QtCore/QJsonDocument>
#include <QtCore/QJsonObject>
#include <QtCore/QSettings>
#include <QtCore/QStandardPaths>
#include <QtCore/QTemporaryDir>
#include <QtCore/QTimer>
#include <QtGui/QAction>
#include <QtGui/QDesktopServices>
#include <QtTest/QSignalSpy>
#include <QtTest/QTest>
#include <QtWebEngineCore/QWebEngineSettings>
#include <QtWebEngineWidgets/QWebEngineView>
#include <QtWidgets/QAbstractButton>
#include <QtWidgets/QApplication>
#include <QtWidgets/QFileDialog>
#include <QtWidgets/QLineEdit>
#include <QtWidgets/QMessageBox>

#include <memory>

namespace {
    QStringList page_errors;
    QtMessageHandler qtest_message_handler;

    // Qt WebEngine logs the messages of the page in the category "js"
    void message_handler(QtMsgType type,
                         const QMessageLogContext& context,
                         const QString& message)
    {
        if (qstrcmp(context.category, "js") == 0 &&
            message.contains("Uncaught"))
            page_errors.append(QString("%1 (%2:%3)")
                                   .arg(message, context.file)
                                   .arg(context.line));

        qtest_message_handler(type, context, message);
    }

    QString quoted(const QString& s)
    {
        const QByteArray a =
            QJsonDocument(QJsonArray{s}).toJson(QJsonDocument::Compact);

        return QString::fromUtf8(a.mid(1, a.size() - 2));
    }

    // the timers of when_open(), deleted at the end of a test
    std::unique_ptr<QObject> watchers;

    // Call f with the next dialog of the given type once it is open. Needed
    // because dialogs block until they are closed.
    template <class Dialog, class F> void when_open(F f)
    {
        QTimer* timer = new QTimer(watchers.get());
        QObject::connect(timer, &QTimer::timeout, timer, [timer, f] {
            Dialog* d =
                qobject_cast<Dialog*>(QApplication::activeModalWidget());
            if (d) {
                timer->deleteLater();
                timer->stop();
                f(d);
            }
        });
        timer->start(20);
    }

    void choose_file(const QString& fname)
    {
        when_open<QFileDialog>([fname](QFileDialog* d) {
            d->findChild<QLineEdit*>("fileNameEdit")->setText(fname);
            QMetaObject::invokeMethod(d, "accept");
        });
    }

    void press(QMessageBox::StandardButton button)
    {
        when_open<QMessageBox>(
            [button](QMessageBox* m) { m->button(button)->click(); });
    }

    QByteArray contents(const QString& fname)
    {
        QFile f(fname);
        return f.open(QIODevice::ReadOnly) ? f.readAll() : QByteArray();
    }

    void write(const QString& fname, const QByteArray& data)
    {
        QFile f(fname);
        QVERIFY(f.open(QIODevice::WriteOnly));
        QCOMPARE(f.write(data), data.size());
    }

    QStringList saved_inputs(const QString& fname)
    {
        QStringList l;
        for (const QJsonValue& v :
             QJsonDocument::fromJson(contents(fname)).array())
            l.append(v.toObject()["input"].toString());
        return l;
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
    void comments();
    void markup();
    void unusual_results();
    void side_effects();
    void plot2d();
    void plot3d();
    void graph();
    void not_a_graph();
    void complete();
    void name_at_data();
    void name_at();
    void symbol_help();
    void statements_data();
    void statements();
    void open();
    void open_second();
    void open_failure();
    void modified();
    void insert_after();
    void use_script();
    void import_script();
    void import_line_ends();
    void math_bar();
    void math_font();
    void line_breaks();
    void output_menu();
    void context_menu();
    void webgl();
    void scripts_path();
    void quit();
    void many_cells();
    void stop();
    void restart();
    void delete_while_busy();
    void close_while_busy();
    void deep_recursion();
    void save();
    void save_failure();
    void close_and_save();
    void export_script();

public slots:
    // for QDesktopServices
    void on_url(const QUrl& url) { _url = url; }

private:
    QUrl _url;

    void trigger(const char* action);
    // the inputs in the page
    QStringList inputs();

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

void GuiTest::trigger(const char* action)
{
    QAction* a = _window->findChild<QAction*>(action);
    QVERIFY(a);
    a->trigger();
}

QStringList GuiTest::inputs()
{
    return js("getAllInputs()").toStringList();
}

void GuiTest::initTestCase()
{
    // Qt Test has installed its own one before
    qtest_message_handler = qInstallMessageHandler(message_handler);
}

void GuiTest::init()
{
    page_errors.clear();
    watchers = std::make_unique<QObject>();

    // an earlier test may have failed before it restored the preferences
    QSettings().clear();
    _prefs = std::make_unique<Preferences>(SCRIPTS_PATH, RESOURCES_PATH);
    _window = std::make_unique<MainWindow>(*_prefs);
    QSignalSpy ready(_window.get(), &MainWindow::ready);
    _window->show();
    QVERIFY(ready.wait(30000));

    // the message of an error doesn't say how it came to it
    js("window.addEventListener('error', e => "
       "console.error('stack: ' + (e.error && e.error.stack)))");
}

void GuiTest::cleanup()
{
    watchers.reset();
    _window.reset();
    _prefs.reset();

    QVERIFY2(page_errors.isEmpty(), qPrintable(page_errors.join("\n")));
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
        QVERIFY(wait_for(output + ".find('mjx-container').length > 0"));
    } else {
        QVERIFY(js(output + ".text()").toString().contains("closing bracket"));
    }
}

void GuiTest::comments()
{
    calculate("a:=5; // the last statement ends before the comment");
    QCOMPARE(js(output + "[0].yacasExpression").toString(), QString("5"));

    calculate("a^2 /* ; */ // \";");
    QCOMPARE(js(output + "[0].yacasExpression").toString(), QString("25"));

    calculate("/* nothing else */");
    QCOMPARE(js(output + "[0].yacasExpression").toString(), QString("True"));
}

// input and output are text, not HTML
void GuiTest::markup()
{
    const QStringList inputs = {
        "If(a<b,1,2)", "\"<b>bold</b> &amp;\"", "aé:=\"zażółć\""};

    for (const QString& input : inputs) {
        calculate(input);
        QCOMPARE(js(cell + ".find('.InputTextarea')[0].editor.getValue()")
                     .toString(),
                 input);
    }

    // the same after evaluating the cell again
    js(cell + ".find('.InputTextarea')[0].editor.focus(); evaluateCurrent()");
    QVERIFY(wait_for("$('img[src*=progressbar]').length === 0"));
    QCOMPARE(
        js(cell + ".find('.InputTextarea')[0].editor.getValue()").toString(),
        inputs.last());

    calculate("Echo(\"1<2 & <i>x</i>\"); WriteString(\"a  b\");");
    QCOMPARE(js(cell + ".find('.SideEffects').text()").toString(),
             QString("1<2 & <i>x</i>\na  b"));
}

void GuiTest::unusual_results()
{
    // spaces and special characters are lost in TeX
    calculate("\"a  b_c #1 $$\"");
    QCOMPARE(js(output + ".text()").toString(), QString("\"a  b_c #1 $$\""));

    // no TeX for operators defined by the user
    calculate("Infix(\"##\",5)");
    calculate("a##b");
    QCOMPARE(js(output + ".text()").toString(), QString("a##b"));

    // nor problems with the next one
    calculate("x/2");
    QCOMPARE(js(output + "[0].texCode").toString().simplified(),
             QString("\\frac{x}{2}"));
}

void GuiTest::side_effects()
{
    calculate("Echo(\"one\"); Echo(\"two\"); 3;");

    QCOMPARE(js(cell + ".find('span').filter((i, e) => "
                       "e.innerText.startsWith('one')).length")
                 .toInt(),
             1);
    QCOMPARE(js(output + "[0].yacasExpression").toString(), QString("3"));

    // errors which don't stop a calculation are printed, but only once
    const QString message = cell + ".find('span').filter((i, e) => "
                                   "e.innerText.startsWith('Error: ')).length";
    calculate("Solve((x-1)*(x^5-x-1), x)");
    QCOMPARE(js(message).toInt(), 1);
    QCOMPARE(js(output + "[0].yacasExpression").toString(), QString("{x==1}"));
    calculate("1+1");
    QCOMPARE(js(message).toInt(), 0);
}

void GuiTest::plot2d()
{
    calculate("Plot2D({x,x^2},0:2)");

    QVERIFY(js(cell + ".hasClass('Plot2D')").toBool());
    QVERIFY(wait_for(output + ".find('svg').length > 0"));
    QCOMPARE(js(output + "[0].data.length").toInt(), 2);
    QCOMPARE(js(output + "[0].data[0].name").toString(), QString("x"));
    QCOMPARE(js(output + "[0].data[1].name").toString(), QString("x^2"));
    QCOMPARE(js(output + "[0].data[1].x.slice(-1)[0]").toDouble(), 2.0);
    QCOMPARE(js(output + "[0].data[1].y.slice(-1)[0]").toDouble(), 4.0);

    // The value at the pole is Infinity. It was drawn as 0.
    calculate("Plot2D(1/x,-1:1)");
    QVERIFY(js(output + "[0].data[0].y[" + output +
               "[0].data[0].x.indexOf(0)] === null")
                .toBool());

    // commas and brackets in names
    calculate("Plot2D({Max(x,0),BinomialCoefficient(4,2)*x},0:1)");
    QCOMPARE(js(output + "[0].data[0].name").toString(), QString("Max(x,0)"));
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

    // an edge with a property, and names with commas
    calculate("Graph({{f(a,1)->b,3},b<->f(a,1)})");
    QVERIFY(js(cell + ".hasClass('Graph')").toBool());
}

// #330: Graph() crashed the program, like anything else that starts like a
// graph or a plot
void GuiTest::not_a_graph()
{
    calculate("Graph({a,b},{})");
    QVERIFY(js(cell + ".hasClass('Graph')").toBool());

    const QStringList inputs = {"Graph()",
                                "Graph(1)",
                                "Graph({},{})",
                                "Graph({a},{b})",
                                "Graph({a,b},{a->c})",
                                "Graph(a,b)+c",
                                "Yagy'Plot2D'Data(1)",
                                "Yagy'Plot3DS'Data({1},{})"};

    for (const QString& input : inputs) {
        calculate(input);
        QVERIFY2(js(cell + ".hasClass('Expression')").toBool(),
                 qPrintable(input));
        QCOMPARE(js(output + "[0].yacasExpression").toString(), input);
    }
}

void GuiTest::complete()
{
    const QStringList hints = _window->complete("ArcS");

    QVERIFY(hints.contains("ArcSin"));
    for (const QString& s : hints)
        QVERIFY(s.startsWith("ArcS"));
}

void GuiTest::name_at_data()
{
    QTest::addColumn<QString>("code");
    QTest::addColumn<int>("position");
    QTest::addColumn<QString>("name");

    QTest::newRow("start") << "Sin(x)" << 0 << "Sin";
    QTest::newRow("middle") << "Sin(x)" << 1 << "Sin";
    QTest::newRow("end") << "Sin(x)" << 3 << "Sin";
    QTest::newRow("argument") << "Sin(x)" << 4 << "x";
    QTest::newRow("end of input") << "1+Sin" << 5 << "Sin";
    QTest::newRow("digits") << "Plot2D(x)" << 2 << "Plot2D";
    QTest::newRow("apostrophe") << "Array'Get(a,1)" << 7 << "Array'Get";
    QTest::newRow("number") << "12+x" << 1 << "";
    QTest::newRow("operator") << "x + y" << 3 << "";
    QTest::newRow("empty") << "" << 0 << "";
}

void GuiTest::name_at()
{
    QFETCH(QString, code);
    QFETCH(int, position);
    QFETCH(QString, name);

    QCOMPARE(yacastext::name_at(code, position), name);
}

// #265: it worked only if the text was selected
void GuiTest::symbol_help()
{
    QDesktopServices::setUrlHandler("https", this, "on_url");

    js("$('#inputExpression')[0].editor.setValue('1 +\\nIntegrate(x)f(x)'); "
       "$('#inputExpression')[0].editor.focus(); "
       "$('#inputExpression')[0].editor.setCursor(1, 4)");
    trigger("actionCurrent_Symbol_Help");
    QTRY_VERIFY(!_url.isEmpty());
    QVERIFY(_url.toString().contains("Integrate"));

    QDesktopServices::unsetUrlHandler("https");
}

void GuiTest::statements_data()
{
    QTest::addColumn<QString>("script");
    QTest::addColumn<QStringList>("list");

    QTest::newRow("empty") << "" << QStringList();
    QTest::newRow("only comments") << " /* a; */ // b;" << QStringList();
    QTest::newRow("no last semicolon") << "a;\nb" << QStringList{"a", "b"};
    QTest::newRow("block") << "[a;b;];c;" << QStringList{"[a;b;]", "c"};
    QTest::newRow("strings")
        << R"("a;\";b";"[";c;)" << QStringList{R"("a;\";b")", R"("[")", "c"};
    QTest::newRow("comments") << "/* a;\n[ */ b; // c;\nd;"
                              << QStringList{"/* a;\n[ */ b", "// c;\nd"};
    // not a comment, the operator is read first
    QTest::newRow("operator") << "a+//;b;" << QStringList{"a+//", "b"};
}

void GuiTest::statements()
{
    QFETCH(QString, script);
    QFETCH(QStringList, list);

    QCOMPARE(yacastext::statements(script), list);
}

void GuiTest::open()
{
    QTemporaryDir dir;
    const QString fname = dir.filePath("my.notebook.ygy");
    write(fname,
          R"([{"input":"a:=2"},{"input":"[\n b:=a+1;\n \"\\\\\";\n b;\n]"},)"
          R"({"input":"\"\u017c\""}])");

    choose_file(fname);
    trigger("action_Open");

    QTRY_COMPARE(inputs().size(), 3);
    QVERIFY(wait_for("$('img[src*=progressbar]').length === 0"));
    QCOMPARE(inputs(),
             (QStringList{"a:=2", "[\n b:=a+1;\n \"\\\\\";\n b;\n]", "\"ż\""}));
    QCOMPARE(
        js(cell + ".prev().find('.Out div')[0].yacasExpression").toString(),
        QString("3"));

    // it is what is in the file
    QCOMPARE(_window->windowTitle(), QString("my.notebook"));
}

// another notebook is opened in a new window
void GuiTest::open_second()
{
    QTemporaryDir dir;
    const QString fname = dir.filePath("second.ygy");
    write(fname, R"([{"input":"2+2"}])");

    calculate("1+1");

    choose_file(fname);
    trigger("action_Open");

    MainWindow* second = nullptr;
    for (QWidget* w : QApplication::topLevelWidgets())
        if (qobject_cast<MainWindow*>(w) && w != _window.get())
            second = qobject_cast<MainWindow*>(w);
    QVERIFY(second);

    QCOMPARE(inputs(), QStringList("1+1"));

    // its page is still loading
    QSignalSpy ready(second, &MainWindow::ready);
    QVERIFY(ready.wait(30000));

    std::unique_ptr<MainWindow> first = std::move(_window);
    _window.reset(second);
    QTRY_COMPARE(inputs(), QStringList("2+2"));
    QCOMPARE(_window->windowTitle(), QString("second"));
}

void GuiTest::open_failure()
{
    QTemporaryDir dir;
    write(dir.filePath("empty.ygy"), "");

    for (const char* name : {"empty.ygy", "missing.ygy"}) {
        QString message;
        when_open<QMessageBox>([&message](QMessageBox* m) {
            message = m->text();
            m->accept();
        });
        _window->open(dir.filePath(name));
        QVERIFY(message.contains(name));
        QVERIFY(_window->windowTitle().startsWith("Untitled"));
    }
}

void GuiTest::modified()
{
    QTemporaryDir dir;
    const QString fname = dir.filePath("a.ygy");
    write(fname, R"([{"input":"1"},{"input":"2"}])");
    _window->open(fname);
    QTRY_COMPARE(inputs().size(), 2);
    QCOMPARE(_window->windowTitle(), QString("a"));

    // evaluating a cell again doesn't change what is saved
    js(cell + ".find('.InputTextarea')[0].editor.focus(); evaluateCurrent()");
    QVERIFY(wait_for("$('img[src*=progressbar]').length === 0"));
    QCOMPARE(_window->windowTitle(), QString("a"));

    js(cell + ".find('.InputTextarea')[0].editor.focus(); deleteCurrent()");
    QCOMPARE(inputs(), QStringList("1"));
    QTRY_COMPARE(_window->windowTitle(), QString("*a"));

    trigger("action_Save");
    QTRY_COMPARE(_window->windowTitle(), QString("a"));
    js(cell + ".find('.InputTextarea')[0].editor.setValue('3')");
    QTRY_COMPARE(_window->windowTitle(), QString("*a"));
}

void GuiTest::insert_after()
{
    js("$('#inputExpression')[0].editor.setValue('x+1'); "
       "$('#inputExpression')[0].editor.focus(); insertAfterCurrent()");
    QCOMPARE(inputs(), QStringList("x+1"));
    QCOMPARE(js("$('#inputExpression')[0].editor.getValue()").toString(),
             QString());
}

void GuiTest::use_script()
{
    QTemporaryDir dir;
    const QString fname = dir.filePath("it's a script.ys");
    write(fname, "used:=17;");

    choose_file(fname);
    trigger("action_Use");
    QTRY_COMPARE(inputs().size(), 1);

    calculate("used");
    QCOMPARE(js(output + "[0].yacasExpression").toString(), QString("17"));
}

void GuiTest::import_script()
{
    QTemporaryDir dir;
    const QString fname = dir.filePath("script.ys");
    write(fname,
          "f'g(x):=[\n  x+1;\n]; // it's a comment;\n"
          "s:=\"ż;\\\"\";\n\nf'g(1);\n");

    choose_file(fname);
    trigger("action_Import");
    QTRY_COMPARE(inputs().size(), 3);
    QCOMPARE(inputs(),
             (QStringList{"f'g(x):=[\n  x+1;\n]",
                          "// it's a comment;\ns:=\"ż;\\\"\"",
                          "f'g(1)"}));
    QVERIFY(wait_for("$('img[src*=progressbar]').length === 0"));
    QCOMPARE(js(output + "[0].yacasExpression").toString(), QString("2"));
}

// a script with the line ends of Windows
void GuiTest::import_line_ends()
{
    QTemporaryDir dir;
    const QString fname = dir.filePath("script.ys");
    write(fname, "s:=\"a\r\nb\";\r\nLength(s);\r\n");

    choose_file(fname);
    trigger("action_Import");
    QTRY_COMPARE(inputs(), (QStringList{"s:=\"a\nb\"", "Length(s)"}));
    QVERIFY(wait_for("$('img[src*=progressbar]').length === 0"));
    QCOMPARE(js(output + "[0].yacasExpression").toString(), QString("3"));
}

void GuiTest::math_bar()
{
    calculate("x^2");

    const QString button = cell + ".find('.MathBarButton')";
    const QString shown = cell + ".find('.MathBar:visible:not(:animated)')";

    // shown and hidden by the same button
    for (int i = 0; i < 2; ++i) {
        js(button + ".click()");
        QVERIFY(wait_for(shown + ".length === 1"));
        js(button + ".click()");
        QVERIFY(wait_for(cell + ".find('.MathBar:visible').length === 0"));
    }

    js(button + ".click()");
    QVERIFY(wait_for(shown + ".length === 1"));
    QCOMPARE(js(cell + ".find('.MathBar').length").toInt(), 1);

    js(cell + ".find('input[value=Integrate]').click()");
    js(cell + ".find('input[name=definite]').click()");
    js(cell + ".find('input[name=from]').val('0')");
    js(cell + ".find('input[name=to]').val('3')");
    js(cell + ".find('button.submitButton').click()");

    QTRY_COMPARE(inputs(), (QStringList{"x^2", "Integrate(x,0,3)x^2"}));
    QVERIFY(wait_for("$('img[src*=progressbar]').length === 0"));
    QCOMPARE(js(output + "[0].yacasExpression").toString(), QString("9"));

    // a double click evaluates too
    calculate("Sin(y)");
    js(button + ".click()");
    QVERIFY(wait_for(shown + ".length === 1"));
    js(cell + ".find('input[value=Derivative]').click().parent().dblclick()");
    QTRY_COMPARE(inputs().last(), QString("D(y)Sin(y)"));
}

void GuiTest::math_font()
{
    const auto fonts = [this] {
        return js("[...document.fonts].filter(f => f.status == 'loaded')"
                  ".map(f => f.family).join()")
            .toString();
    };
    const QString math = output + ".find('mjx-container')";
    const auto width = [this, math] {
        return js(math + ".find('mjx-math').width()").toDouble();
    };

    calculate("x^2+1");
    QVERIFY(wait_for(math + ".length === 1"));
    QTRY_VERIFY(fonts().contains("MJX-NCM"));
    const double normal = width();

    _prefs->set_math_font("STIX");
    QTRY_VERIFY(fonts().contains("MJX-STX"));

    _prefs->set_math_font("TeX");
    QTRY_VERIFY(fonts().contains("MJX-TEX"));

    _prefs->set_math_font("Default");
    _prefs->set_math_font_scale(160);
    QTRY_VERIFY(width() > 1.9 * normal);
    QCOMPARE(js(math + ".length").toInt(), 1);

    _prefs->set_math_font_scale(80);
    QTRY_COMPARE(width(), normal);
}

// long results are broken into lines, again if the window is resized
void GuiTest::line_breaks()
{
    const QString math = output + ".find('mjx-container')";
    const QString fits = output + ".find('.Math')[0].scrollWidth <= " +
                         output + ".find('.Math')[0].clientWidth";

    _window->resize(1100, _window->height());
    calculate("Expand((x+1)^30)");
    QVERIFY(wait_for(math + ".length === 1"));
    QVERIFY(wait_for(fits));
    const double height = js(math + ".height()").toDouble();

    // at some of these widths MathJax alone makes lines that are too long
    js("$(window).on('resize', () => { window.resized = true; }); 0");
    for (int width : {1000, 937, 849, 816, 717}) {
        js("window.resized = false");
        _window->resize(width, _window->height());
        QVERIFY2(wait_for("window.resized"),
                 qPrintable(QString("window %1, page %2")
                                .arg(_window->width())
                                .arg(js("innerWidth").toInt())));
        // the page breaks the lines when its size hasn't changed for a while
        QTest::qWait(400);
        QVERIFY(wait_for(fits));
    }
    QVERIFY(js(math + ".height()").toDouble() > height);
}

void GuiTest::output_menu()
{
    calculate("x/2");

    const auto choose = [this](const QString& item) {
        js(cell + ".find('.Out > td').last().trigger($.Event('contextmenu', "
                  "{pageX: 100, pageY: 100}))");
        QCOMPARE(js("$('.OutputMenu li').length").toInt(), 2);
        js("$('.OutputMenu li:contains(" + item + ")').click()");
        QCOMPARE(js("$('.OutputMenu').length").toInt(), 0);
    };

    QGuiApplication::clipboard()->clear();
    choose("TeX");
    QTRY_COMPARE(QGuiApplication::clipboard()->text().simplified(),
                 QString("\\frac{x}{2}"));
    choose("Yacas");
    QTRY_COMPARE(QGuiApplication::clipboard()->text(), QString("x/2"));

    // a click elsewhere closes it
    js(cell + ".find('.Out > td').last().trigger($.Event('contextmenu', "
              "{pageX: 100, pageY: 100})); $('#Elements').mousedown()");
    QCOMPARE(js("$('.OutputMenu').length").toInt(), 0);
}

void GuiTest::context_menu()
{
    QWebEngineView* view = _window->findChild<QWebEngineView*>("webEngineView");

    // it would delete the notebook
    QVERIFY(!view->pageAction(QWebEnginePage::Reload)->isVisible());
    QVERIFY(view->pageAction(QWebEnginePage::Copy)->isVisible());
}

void GuiTest::webgl()
{
    const auto enabled = [this] {
        return _window->findChild<QWebEngineView*>("webEngineView")
            ->settings()
            ->testAttribute(QWebEngineSettings::WebGLEnabled);
    };

    QVERIFY(enabled());
    _prefs->set_enable_WebGL(false);
    QVERIFY(!enabled());
    _prefs->set_enable_WebGL(true);
    QVERIFY(enabled());
}

// a directory of scripts that doesn't exist any more
void GuiTest::scripts_path()
{
    calculate("a:=1");
    const auto type = [this] {
        return js(output + "[0].yacasExpression").toString();
    };

    QTemporaryDir dir;
    _prefs->set_custom_scripts_path(dir.path() + "/");

    QString message;
    when_open<QMessageBox>([&message](QMessageBox* m) {
        message = m->text();
        m->accept();
    });

    // the preferences dialog doesn't accept such a directory, but the settings
    // can have it
    QSettings().setValue("Engine/scripts_path_default", false);
    MainWindow* second = MainWindow::create(*_prefs);
    QVERIFY(message.contains(dir.path()));
    QVERIFY(_prefs->get_scripts_path_default());
    second->close();

    calculate("2+2");
    QCOMPARE(type(), QString("4"));
}

void GuiTest::quit()
{
    QPointer<MainWindow> second = MainWindow::create(*_prefs);
    QSignalSpy ready(second, &MainWindow::ready);
    QVERIFY(ready.wait(30000));

    calculate("1+1");

    // all windows stay if the user cancels
    press(QMessageBox::Cancel);
    trigger("action_Quit");
    QVERIFY(_window->isVisible());
    QVERIFY(second && second->isVisible());

    press(QMessageBox::Close);
    trigger("action_Quit");
    QVERIFY(!_window->isVisible());
    // closed windows are deleted
    QTRY_VERIFY(!second);
}

// Yacas calculates one cell while the result of another one is converted
void GuiTest::many_cells()
{
    js("for (let i = 1; i <= 40; ++i) calculate('Expand((x+' + i + ')^10)')");
    QVERIFY(wait_for("$('img[src*=progressbar]').length === 0", 60000));
    QCOMPARE(js("$('tbody.Expression').length").toInt(), 40);
}

void GuiTest::stop()
{
    QAction* stop = _window->findChild<QAction*>("action_Stop");
    QTRY_VERIFY(!stop->isEnabled());

    js("calculate('While(True) 1;'); calculate('1+1')");
    QTRY_VERIFY(stop->isEnabled());
    stop->trigger();

    QVERIFY(wait_for("$('img[src*=progressbar]').length === 0"));
    QVERIFY(js(cell + ".prev().hasClass('Error')").toBool());
    QCOMPARE(js(output + "[0].yacasExpression").toString(), QString("2"));
    QTRY_VERIFY(!stop->isEnabled());
}

// This is when one restarts yacas. The window didn't react any more.
void GuiTest::restart()
{
    QAction* stop = _window->findChild<QAction*>("action_Stop");

    calculate("a:=1");
    js("calculate('While(True) TrapError(D(x)Sin(x),1)'); "
       "calculate('2+2')");
    QTRY_VERIFY(stop->isEnabled());

    press(QMessageBox::Yes);
    trigger("action_Restart");

    // no cell is left waiting
    QVERIFY(wait_for("$('img[src*=progressbar]').length === 0"));
    QCOMPARE(js("$('tbody.Error').length").toInt(), 2);

    calculate("a");
    QCOMPARE(js(output + "[0].yacasExpression").toString(), QString("a"));

    // the action still works
    QTRY_VERIFY(!stop->isEnabled());
    js("calculate('While(True) 1')");
    QTRY_VERIFY(stop->isEnabled());
    stop->trigger();
    QVERIFY(wait_for("$('img[src*=progressbar]').length === 0"));
}

void GuiTest::delete_while_busy()
{
    js("calculate('For(i:=0,i<20000,i++) 1; 1'); calculate('2+2')");
    js(cell + ".prev().find('.InputTextarea')[0].editor.focus(); "
              "deleteCurrent()");
    QVERIFY(wait_for("$('img[src*=progressbar]').length === 0"));
    QCOMPARE(inputs(), QStringList("2+2"));
}

void GuiTest::close_while_busy()
{
    js("calculate('While(True) 1'); calculate('1+1')");
    QTRY_VERIFY(_window->findChild<QAction*>("action_Stop")->isEnabled());
    _window.reset();
    QTest::qWait(200);
}

void GuiTest::deep_recursion()
{
    calculate("f(n):=If(n=0,0,1+f(n-1))");
    calculate("MaxEvalDepth(100000); f(500)");
    QCOMPARE(js(output + "[0].yacasExpression").toString(), QString("500"));
    calculate("f(100000)");
    QVERIFY(js(cell + ".hasClass('Error')").toBool());
}

// #356: the program crashed and left an empty file
void GuiTest::save()
{
    QTemporaryDir dir;
    const QString fname = dir.filePath("notebook");

    calculate("1+1");
    calculate("a:=\"zażółć\"");

    choose_file(fname);
    trigger("action_Save_As");

    // the suffix is added
    const QStringList inputs = {"1+1", "a:=\"zażółć\""};
    QTRY_COMPARE(saved_inputs(fname + ".ygy"), inputs);
    QTRY_COMPARE(_window->windowTitle(), QString("notebook"));

    // no dialog the second time
    calculate("2+2");
    QCOMPARE(_window->windowTitle(), QString("*notebook"));
    trigger("action_Save");
    QTRY_COMPARE(saved_inputs(fname + ".ygy"), inputs + QStringList("2+2"));
}

void GuiTest::save_failure()
{
    QTemporaryDir dir;

    calculate("1+1");

    QString message;
    when_open<QMessageBox>([&message](QMessageBox* m) {
        message = m->text();
        m->accept();
    });

    const QString fname = dir.filePath("a.ygy");
    choose_file(fname);
    trigger("action_Save_As");
    QTRY_VERIFY(QFile::exists(fname));

    calculate("2+2");

    // a directory can't be replaced by a file
    QVERIFY(QFile::remove(fname));
    QVERIFY(QDir().mkdir(fname));
    trigger("action_Save");
    QTRY_VERIFY(message.contains("a.ygy"));
    QVERIFY(_window->windowTitle().startsWith("*"));
}

void GuiTest::close_and_save()
{
    QTemporaryDir dir;
    const QString fname = dir.filePath("closed.ygy");

    calculate("1+1");

    press(QMessageBox::Cancel);
    QVERIFY(!_window->close());
    QVERIFY(_window->isVisible());

    // cancelling the file dialog keeps the window open too
    press(QMessageBox::Save);
    when_open<QFileDialog>([](QFileDialog* d) { d->reject(); });
    QVERIFY(!_window->close());
    QTest::qWait(500);
    QVERIFY(_window->isVisible());

    press(QMessageBox::Save);
    choose_file(fname);
    _window->close();
    QTRY_VERIFY(!_window->isVisible());
    QCOMPARE(saved_inputs(fname), QStringList("1+1"));
}

void GuiTest::export_script()
{
    QTemporaryDir dir;
    const QString fname = dir.filePath("script.ys");

    calculate("a:=1");
    calculate("Echo(\"ż\");");

    // changed, but not evaluated again
    js(cell + ".prev().find('.InputTextarea')[0].editor.setValue('a:=2')");

    choose_file(fname);
    trigger("action_Export");
    QTRY_COMPARE(contents(fname), QByteArray("a:=2;\nEcho(\"ż\");\n"));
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

    GuiTest test;
    return QTest::qExec(&test, argc, argv);
}

#include "gui_test.moc"
