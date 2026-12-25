#include "pagebridge.h"

#include "mainwindow.h"

PageBridge::PageBridge(MainWindow& window) : QObject(&window), _window(window)
{
}

void PageBridge::eval(int idx, const QString& expr)
{
    _window.eval(idx, expr);
}

QStringList PageBridge::complete(const QString& prefix)
{
    return _window.complete(prefix);
}

void PageBridge::help(const QString& text, int position)
{
    _window.help(text, position);
}

void PageBridge::copyToClipboard(const QString& text)
{
    _window.copyToClipboard(text);
}

void PageBridge::on_initComplete()
{
    _window.on_initComplete();
}

void PageBridge::on_contentsChanged()
{
    _window.on_contentsChanged();
}
