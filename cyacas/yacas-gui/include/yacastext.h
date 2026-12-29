#ifndef YACASTEXT_H
#define YACASTEXT_H

#include <QtCore/QString>
#include <QtCore/QStringList>

#include <optional>
#include <utility>

// Functions for the text of yacas expressions. They only need to know what
// strings and comments look like and which brackets belong together.
namespace yacastext {
    // The code with a semicolon after its last statement, if it isn't there
    // yet. Empty if there are only spaces and comments.
    QString terminated(const QString& code);

    // The name at the position or right before it, empty if there is none
    QString name_at(const QString& code, qsizetype position);

    // The statements of a script, without the semicolons between them
    QStringList statements(const QString& script);

    // A string literal
    QString quoted(const QString& text);

    // The items of the list {a,b,...}
    std::optional<QStringList> list_items(const QString& expr);

    // The arguments of a call of the function, f(a,b,...)
    std::optional<QStringList> arguments(const QString& expr,
                                         const QString& function);

    // The operands of an infix operator
    std::optional<std::pair<QString, QString>> operands(const QString& expr,
                                                        const QString& op);
}

#endif
