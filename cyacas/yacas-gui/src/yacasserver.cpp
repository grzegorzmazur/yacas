#include "yacasserver.h"

#include <QCoreApplication>
#include <QMutexLocker>

YacasServer::YacasServer(const QString& scripts_path, QObject* parent) :
    QObject(parent)
{
    _requests.shutdown = false;

    _engine = new YacasEngine(scripts_path, _requests);
    _engine->moveToThread(&_engine_thread);

    // as much as the main thread usually has, for deep recursion; the default
    // is only 512 KB on macOS and 1 MB on Windows
    _engine_thread.setStackSize(8 * 1024 * 1024);

    _engine_thread.start();
    connect(this,
            &YacasServer::start_processing,
            _engine,
            &YacasEngine::on_start_processing);
    connect(_engine, &YacasEngine::busy, this, &YacasServer::busy);
    connect(_engine, &YacasEngine::processed, this, [](YacasRequest* request) {
        emit request->answered();
    });

    emit start_processing();
}

YacasServer::~YacasServer()
{
    QQueue<YacasRequest*> waiting;

    {
        QMutexLocker lock(&_requests.mtx);
        _requests.shutdown = true;
        _requests.waiting.swap(waiting);
        _requests.cnd.wakeAll();
    }

    // Stop the current evaluation. Once may not be enough, because a script
    // can handle the error.
    _engine_thread.quit();
    do
        _engine->cancel();
    while (!_engine_thread.wait(50));

    delete _engine;

    // deliver the last answers of the engine
    QCoreApplication::sendPostedEvents(this);

    for (YacasRequest* request : waiting) {
        request->set_answer(YacasRequest::ERROR, "Not evaluated", "");
        emit request->answered();
    }
}

void YacasServer::submit(YacasRequest* request)
{
    QMutexLocker lock(&_requests.mtx);
    _requests.waiting.enqueue(request);
    _requests.cnd.wakeAll();
}

void YacasServer::cancel()
{
    _engine->cancel();
}

QStringList YacasServer::symbols() const
{
    return _engine->symbols();
}
