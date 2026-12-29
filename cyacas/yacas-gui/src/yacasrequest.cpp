#include "yacasrequest.h"

YacasRequest::YacasRequest(const QString& expr, QObject* parent) :
    QObject(parent), _expr(expr), _result_type(ERROR)
{
}

QString YacasRequest::expr() const
{
    return _expr;
}

void YacasRequest::set_answer(ResultType type,
                              const QString& result,
                              const QString& side_effects)
{
    _result_type = type;
    _result = result;
    _side_effects = side_effects;
}

YacasRequest::ResultType YacasRequest::result_type() const
{
    return _result_type;
}

QString YacasRequest::result() const
{
    return _result;
}

QString YacasRequest::side_effects() const
{
    return _side_effects;
}
