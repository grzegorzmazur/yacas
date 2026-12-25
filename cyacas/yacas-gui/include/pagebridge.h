#ifndef PAGEBRIDGE_H
#define PAGEBRIDGE_H

#include <QtCore/QObject>
#include <QtCore/QStringList>

class MainWindow;

// What the notebook page can call. It is the object "yacas" in the page. The
// page doesn't get the window itself, because all properties, signals and
// slots of a registered object are published.
class PageBridge: public QObject {
    Q_OBJECT
public:
    explicit PageBridge(MainWindow& window);

public slots:
    void eval(int idx, const QString& expr);
    QStringList complete(const QString& prefix);
    void help(const QString& text, int position);
    void copyToClipboard(const QString& text);

    void on_initComplete();
    void on_contentsChanged();

private:
    MainWindow& _window;
};

#endif
