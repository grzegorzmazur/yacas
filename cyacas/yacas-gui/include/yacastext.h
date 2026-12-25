#ifndef YACASTEXT_H
#define YACASTEXT_H

#include <QtCore/QString>

// Functions for the text of yacas expressions. They only need to know what
// strings and comments look like and which brackets belong together.
namespace yacastext {
    // The code with a semicolon after its last statement, if it isn't there
    // yet. Empty if there are only spaces and comments.
    QString terminated(const QString& code);
}

#endif
