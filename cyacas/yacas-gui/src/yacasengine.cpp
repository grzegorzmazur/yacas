#include "yacasengine.h"

#include <string>

#include <QtCore/QFile>
#include <QtCore/QMutexLocker>
#include <QtCore/QSet>

YacasEngine::YacasEngine(const QString& scripts_path,
                         YacasRequestQueue& requests,
                         QObject* parent) :
    QObject(parent), _requests(requests), _yacas(new CYacas(_side_effects))
{
    if (!QFile(scripts_path + "yacasinit.ys").exists())
        throw std::runtime_error(QString("Invalid yacas scripts path: %1")
                                     .arg(scripts_path)
                                     .toStdString());

    _yacas->Evaluate(std::string("DefaultDirectory(\"") +
                     scripts_path.toStdString() + std::string("\");"));
    _yacas->Evaluate("Load(\"yacasinit.ys\");");

    _yacas->Evaluate("Plot2D'outputs();");
    _yacas->Evaluate("UnProtect(Plot2D'outputs);");
    _yacas->Evaluate("Plot2D'yagy(values_IsList, _options'hash) <-- "
                     "Yagy'Plot2D'Data(values, options'hash);");
    _yacas->Evaluate(
        "Plot2D'outputs() := { {\"default\", \"yagy\"}, {\"data\", "
        "\"Plot2D'data\"}, {\"gnuplot\", \"Plot2D'gnuplot\"}, {\"java\", "
        "\"Plot2D'java\"}, {\"yagy\", \"Plot2D'yagy\"}, };");
    _yacas->Evaluate("Protect(Plot2D'outputs);");
    _yacas->Evaluate("Plot3DS'outputs();");
    _yacas->Evaluate("UnProtect(Plot3DS'outputs);");
    _yacas->Evaluate("Plot3DS'yagy(values_IsList, _options'hash) <-- "
                     "Yagy'Plot3DS'Data(values, options'hash);");
    _yacas->Evaluate("Plot3DS'outputs() := { {\"default\", \"yagy\"}, "
                     "{\"data\", \"Plot3DS'data\"}, {\"gnuplot\", "
                     "\"Plot3DS'gnuplot\"}, {\"yagy\", \"Plot3DS'yagy\"},};");
    _yacas->Evaluate("Protect(Plot3DS'outputs);");

    _update_symbols();
}

YacasEngine::~YacasEngine()
{
    delete _yacas;
}

void YacasEngine::cancel()
{
    _yacas->getDefEnv().getEnv().stop_evaluation = true;
}

QStringList YacasEngine::symbols() const
{
    QMutexLocker lock(&_symbols_mtx);
    return _symbols;
}

void YacasEngine::on_start_processing()
{
    QMutexLocker lock(&_requests.mtx);

    while (!_requests.shutdown) {
        if (_requests.waiting.empty()) {
            emit busy(false);

            // a request can come before this thread waits for it
            while (_requests.waiting.empty() && !_requests.shutdown)
                _requests.cnd.wait(&_requests.mtx);

            if (_requests.shutdown)
                return;

            emit busy(true);
        }

        YacasRequest* request = _requests.waiting.dequeue();

        // a late cancel() of the previous request
        _yacas->getDefEnv().getEnv().stop_evaluation = false;

        // Beware of low flying butterflies
        lock.unlock();
        _process(request);
        lock.relock();
    }
}

void YacasEngine::_process(YacasRequest* request)
{
    _side_effects.clear();
    _side_effects.str("");
    _yacas->Evaluate((request->expr() + ";").toStdString());
    _yacas->ReportErrors();

    _update_symbols();

    const QString side_effects = QString::fromStdString(_side_effects.str());

    if (!_yacas->IsError()) {
        const QString result = QString::fromStdString(_yacas->Result());
        request->set_answer(YacasRequest::EXPRESSION,
                            result.left(result.length() - 1).trimmed(),
                            side_effects);
    } else {
        request->set_answer(YacasRequest::ERROR,
                            QString::fromStdString(_yacas->Error()).trimmed(),
                            side_effects);
    }

    emit processed(request);
}

void YacasEngine::_update_symbols()
{
    QMutexLocker lock(&_symbols_mtx);

    _symbols.clear();

    for (auto op : _yacas->getDefEnv().getEnv().PreFix())
        _symbols.push_back(QString::fromStdString(*op.first));

    for (auto op : _yacas->getDefEnv().getEnv().InFix())
        _symbols.push_back(QString::fromStdString(*op.first));

    for (auto op : _yacas->getDefEnv().getEnv().PostFix())
        _symbols.push_back(QString::fromStdString(*op.first));

    for (auto op : _yacas->getDefEnv().getEnv().Bodied())
        _symbols.push_back(QString::fromStdString(*op.first));

    for (auto op : _yacas->getDefEnv().getEnv().CoreCommands())
        _symbols.push_back(QString::fromStdString(*op.first));

    for (auto& op : _yacas->getDefEnv().getEnv().UserFunctions())
        _symbols.push_back(QString::fromStdString(*op.first));

    _symbols.removeDuplicates();
    _symbols.sort();
}
