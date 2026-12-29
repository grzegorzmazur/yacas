#ifndef YACASREQUEST_H
#define YACASREQUEST_H

#include <QObject>

class YacasRequest: public QObject {
    Q_OBJECT
public:
    explicit YacasRequest(const QString& expr, QObject* parent = nullptr);

    enum ResultType {
        EXPRESSION,
        ERROR
    };

    QString expr() const;

    // called in the thread of the engine, before answered() is emitted
    void set_answer(ResultType type,
                    const QString& result,
                    const QString& side_effects);

    ResultType result_type() const;
    QString result() const;
    QString side_effects() const;

signals:
    // Emitted by the server in its own thread. The engine doesn't use the
    // request any more, so that it can be deleted.
    void answered();

private:
    const QString _expr;
    ResultType _result_type;
    QString _result;
    QString _side_effects;
};

#endif // YACASREQUEST_H
