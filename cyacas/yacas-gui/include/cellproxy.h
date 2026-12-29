#ifndef CELLPROXY_H
#define	CELLPROXY_H

#include <QtCore/QObject>
#include <QtWebEngineCore/QWebEnginePage>

#include "yacasrequest.h"
#include "yacasserver.h"

class CellProxy: public QObject {
    Q_OBJECT
public:
    CellProxy(QWebEnginePage* page, int idx, QString expr, YacasServer& yacas_server, CYacas& yacas2tex, QObject* parent);
    ~CellProxy();
    
private slots:
    void on_answered();

private:
    QWebEnginePage* _page;
    const int _idx;
    QString _expr;
    CYacas& _yacas2tex;

    YacasRequest* _request;
};

#endif	/* CELLPROXY_H */

