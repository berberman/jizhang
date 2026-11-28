import 'dart:async';
import 'dart:convert';

import 'package:flutter/material.dart';
import 'package:flutter_test/flutter_test.dart';
import 'package:go_router/go_router.dart';
import 'package:http/http.dart' as http;
import 'package:http/testing.dart';
import 'package:jizhang_client/core/api_client.dart';
import 'package:package_info_plus/package_info_plus.dart';
import 'package:jizhang_client/app.dart';
import 'package:jizhang_client/core/auth_browser.dart';
import 'package:jizhang_client/core/auth_flow_controller.dart';
import 'package:jizhang_client/core/jizhang_repository.dart';
import 'package:jizhang_client/core/session_controller.dart';

const _alice = {'userId': 'alice-id', 'username': 'alice', 'displayName': 'Alice'};
const _bob = {'userId': 'bob-id', 'username': 'bob', 'displayName': 'Bob'};
http.Response _json(Object value) => http.Response(jsonEncode(value), 200);
http.Response _cookie([String name = 'alice']) => _json({
  'csrfToken': 'csrf-$name', 'loginUser': name == 'alice' ? _alice : _bob,
});
http.Response _bearer([String name = 'alice']) => _json({
  'accessToken': 'bearer-$name', 'loginUser': name == 'alice' ? _alice : _bob,
});

class _Browser implements AuthBrowser {
  Map<String, String>? proof;
  @override
  bool get supported => true;
  @override
  void clearPending() { proof = null; }
  @override
  Map<String, String>? readPending() => proof;
  @override
  void savePending(Map<String, String> value) { proof = value; }
  @override
  Future<String> newVerifier() async => 'verifier';
  @override
  Future<String> challenge(String verifier) async => 'challenge';
  @override
  void navigate(Uri url) {}
  @override
  void replaceUrl(Uri url) {}
}

SessionController _session(Future<http.Response> Function(http.Request) handler,
    {bool browser = true, AuthBrowser? authBrowser}) {
  late SessionController session;
  final api = ApiClient(baseUri: Uri.parse('https://app.test/api'),
    httpClient: MockClient(handler), accessToken: () => session.accessToken);
  session = SessionController(JizhangRepository(api), useBrowserSessions: browser, authBrowser: authBrowser);
  addTearDown(session.dispose);
  return session;
}

void main() {
  test('only HTTPS same-origin web opts into cookie sessions', () {
    final document = Uri.parse('https://app.test/#/groups');
    bool enabled(String api, {bool web = true, Uri? page}) => supportsBrowserSessions(
      isWeb: web, apiBase: Uri.parse(api), documentUri: page ?? document);
    expect(enabled('https://app.test/api'), isTrue);
    expect(enabled('https://app.test:443/api'), isTrue);
    expect(enabled('https://app.test:444/api'), isFalse);
    expect(enabled('https://api.test/api'), isFalse);
    expect(enabled('http://app.test/api', page: Uri.parse('http://app.test/')), isFalse);
    expect(enabled('https://app.test/api', web: false), isFalse);
  });

  test('password login exchanges bearer before acceptance and binds application requests only', () async {
    final exchange = Completer<http.Response>();
    final started = Completer<void>();
    final requests = <http.Request>[];
    final session = _session((request) async {
      requests.add(request);
      if (request.url.path.endsWith('/auth/login')) return _bearer();
      if (request.url.path.endsWith('/auth/session')) {
        expect(request.method, 'POST');
        expect(request.headers['Authorization'], 'Bearer bearer-alice');
        expect(request.headers['X-Jizhang-CSRF'], 'establish');
        expect(request.body, isEmpty);
        expect(request.headers.containsKey('Sec-Fetch-Site'), isFalse);
        started.complete();
        return exchange.future;
      }
      return _json({});
    });
    final login = session.login('alice', 'password');
    await started.future;
    expect(session.isAuthenticated, isFalse);
    expect(session.accessToken, isNull);
    exchange.complete(_cookie());
    await login;
    expect(session.isAuthenticated, isTrue);
    expect(session.accessToken, isNull);
    for (final method in ['GET', 'POST', 'PUT', 'DELETE']) {
      await session.repository.api.request(method, ['groups', 'group-id']);
      expect(requests.last.headers['X-Jizhang-CSRF'], 'csrf-alice');
      expect(requests.last.headers.containsKey('Authorization'), isFalse);
    }
    await session.repository.api.request('GET', ['users', 'me']);
    expect(requests.last.headers['X-Jizhang-CSRF'], 'csrf-alice');
    for (final path in [['currencies'], ['auth', 'options'], ['operator', 'users']]) {
      await session.repository.api.request('GET', path);
      expect(requests.last.headers.containsKey('X-Jizhang-CSRF'), isFalse);
      expect(requests.last.headers.containsKey('Authorization'), isFalse);
    }
  });

  test('off-mode login retains the original bearer flow', () async {
    final requests = <http.Request>[];
    final session = _session((request) async {

      requests.add(request);
      return request.url.path.endsWith('/auth/login') ? _bearer() : _json({});
    }, browser: false);
    await session.login('alice', 'password');
    expect(session.accessToken, 'bearer-alice');
    await session.repository.api.request('GET', ['users', 'me']);
    expect(requests, hasLength(2));
    expect(requests.last.headers['Authorization'], 'Bearer bearer-alice');
    expect(requests.last.headers.containsKey('X-Jizhang-CSRF'), isFalse);
  });

  test('restore sends no bearer and accepts only the cookie response', () async {
    final session = _session((request) async {
      expect(request.url.path, '/api/auth/session');
      expect(request.method, 'GET');
      expect(request.headers['X-Jizhang-CSRF'], 'restore');
      expect(request.headers.containsKey('Authorization'), isFalse);
      return _cookie();
    });
    await session.restoreBrowserSession();
    expect(session.isAuthenticated, isTrue);
    expect(session.accessToken, isNull);
    expect(session.user!.username, 'alice');
  });

  test('restore 401 is signed out but transient errors offer reload', () async {

    var status = 401;
    final session = _session((_) async => http.Response('unavailable', status));
    await session.restoreBrowserSession();
    expect(session.status, SessionStatus.unauthenticated);
    expect(session.message, isNull);
    status = 503;
    await session.restoreBrowserSession();
    expect(session.status, SessionStatus.error);
    expect(session.message, contains('reload'));
  });

  test('restore timeout cannot later establish a session', () async {
    final response = Completer<http.Response>();
    final session = _session((_) => response.future);
    await session.restoreBrowserSession(timeout: Duration.zero);
    expect(session.status, SessionStatus.error);
    response.complete(_cookie());
    await Future<void>.delayed(Duration.zero);
    expect(session.isAuthenticated, isFalse);
  });

  test('late protected 401 does not retire a newer cookie session', () async {
    final response = Completer<http.Response>();
    final started = Completer<void>();
    var name = 'alice';
    final session = _session((request) async {
      if (request.url.path.endsWith('/auth/login')) return _bearer(name);
      if (request.url.path.endsWith('/auth/session')) return _cookie(name);
      started.complete();
      return response.future;
    });
    await session.login('alice', 'password');
    final oldRequest = session.repository.api.request('GET', ['groups']);
    final rejected = expectLater(oldRequest, throwsA(isA<ApiException>()));
    await started.future;
    name = 'bob';
    await session.login('bob', 'password');
    response.complete(http.Response('expired', 401));
    await rejected;
    expect(session.isAuthenticated, isTrue);
    expect(session.user!.username, 'bob');
    expect(session.csrfToken, 'csrf-bob');
  });

  for (final revoked in [false, true]) {
    test('ambiguous logout probes once, revoked=$revoked', () async {
      var logoutRequests = 0;
      var checks = 0;
      final session = _session((request) async {
        if (request.url.path.endsWith('/auth/login')) return _bearer();
        if (request.url.path.endsWith('/auth/session')) return _cookie();
        expect(request.headers['X-Jizhang-CSRF'], 'csrf-alice');
        expect(request.headers.containsKey('Authorization'), isFalse);
        if (request.method == 'POST') {
          logoutRequests++;
          return http.Response('Provider sign-out unavailable', 503);
        }
        checks++;
        return revoked ? http.Response('expired', 401) : _json({});
      });
      await session.login('alice', 'password');
      await session.logout(provider: true);
      expect(logoutRequests, 1);
      expect(checks, 1);
      expect(session.isAuthenticated, !revoked);
      expect(session.message, isNotNull);
      if (!revoked) {
        expect(session.message, contains('Try signing out again'));
        await session.logout();
        expect(logoutRequests, 2);
        expect(checks, 2);
      }
    });
  }

  test('successful cookie logout clears the bound credential', () async {
    var revoked = false;
    final session = _session((request) async {
      if (request.url.path.endsWith('/auth/login')) return _bearer();
      if (request.url.path.endsWith('/auth/session')) {
        return revoked ? http.Response('expired', 401) : _cookie();
      }
      expect(request.url.path, '/api/users/me/logout');
      revoked = true;
      return http.Response('', 204);
    });
    await session.login('alice', 'password');
    await session.logout();
    expect(session.isAuthenticated, isFalse);
    expect(session.csrfToken, isNull);
    await session.restoreBrowserSession();
    expect(session.isAuthenticated, isFalse);
  });

  test('late cookie logout failure cannot affect a newer session or probe it', () async {
    final response = Completer<http.Response>();
    final started = Completer<void>();
    var name = 'alice';
    var checks = 0;
    final session = _session((request) async {
      if (request.url.path.endsWith('/auth/login')) return _bearer(name);
      if (request.url.path.endsWith('/auth/session')) return _cookie(name);
      if (request.url.path.endsWith('/logout')) { started.complete(); return response.future; }
      checks++;
      return http.Response('expired', 401);
    });
    await session.login('alice', 'password');
    final logout = session.logout();
    await started.future;
    name = 'bob';
    await session.login('bob', 'password');
    response.complete(http.Response('unavailable', 503));
    await logout;
    expect(session.user!.username, 'bob');
    expect(session.message, isNull);
    expect(checks, 0);
  });

  test('OIDC callback accepts the exchanged cookie and retains its exact return link', () async {
    final browser = _Browser();
    final verifier = List.filled(43, 'v').join();
    final session = _session((request) async {
      if (request.url.path.endsWith('/oidc/exchange')) {
        return _json({'status': 'authenticated', 'session': jsonDecode(_bearer().body)});
      }
      expect(request.url.path, '/api/auth/session');
      expect(request.headers['Authorization'], 'Bearer bearer-alice');
      return _cookie();
    }, authBrowser: browser);
    final flow = AuthFlowController(session: session);
    addTearDown(flow.dispose);
    const link = '/groups/group-id/records/record-id';
    browser.proof = {'flowId': 'flow-id', 'browserVerifier': verifier, 'returnTo': link,
      'purpose': 'login', 'createdAt': DateTime.now().toUtc().toIso8601String()};
    final route = await flow.handleCallback(Uri.parse('/auth/oidc/callback?flow=flow-id&code=code'));
    expect(route, link);
    expect(flow.pending, isFalse);
    expect(session.isAuthenticated, isTrue);
    expect(session.accessToken, isNull);
  });

  test('OIDC cookie exchange failure releases pending state and exposes the error', () async {
    final browser = _Browser();
    final session = _session((request) async {
      if (request.url.path.endsWith('/oidc/exchange')) {
        return _json({'status': 'authenticated', 'session': jsonDecode(_bearer().body)});
      }
      return http.Response('Session exchange unavailable', 503);
    }, authBrowser: browser);
    final flow = AuthFlowController(session: session);
    addTearDown(flow.dispose);
    browser.proof = {'flowId': 'flow-id', 'browserVerifier': List.filled(43, 'v').join(),
      'returnTo': '/groups', 'purpose': 'login', 'createdAt': DateTime.now().toUtc().toIso8601String()};
    expect(await flow.handleCallback(Uri.parse('/auth/oidc/callback?flow=flow-id&code=code')), isNull);
    expect(flow.pending, isFalse);
    expect(flow.error, 'Session exchange unavailable');
    expect(session.isAuthenticated, isFalse);
    expect(session.accessToken, isNull);
  });
  test('overlapping cookie exchanges finish in authentication order', () async {
    final first = Completer<http.Response>();
    final started = Completer<void>();
    final exchanges = <String>[];
    final session = _session((request) async {
      if (request.url.path.endsWith('/auth/login')) {
        final name = (jsonDecode(request.body) as Map)['loginIdentifier'] as String;
        return _bearer(name);
      }
      final token = request.headers['Authorization']!;
      exchanges.add(token);
      if (token.endsWith('alice')) { started.complete(); return first.future; }
      return _cookie('bob');
    });
    final alice = session.login('alice', 'password');
    await started.future;
    final bob = session.login('bob', 'password');
    await Future<void>.delayed(Duration.zero);
    expect(exchanges, ['Bearer bearer-alice']);
    first.complete(_cookie());
    await Future.wait([alice, bob]);
    expect(exchanges, ['Bearer bearer-alice', 'Bearer bearer-bob']);
    expect(session.user!.username, 'bob');
    expect(session.csrfToken, 'csrf-bob');
  });
  testWidgets('restored session keeps the initial groups link without showing login', (tester) async {
    PackageInfo.setMockInitialValues(appName: 'Jizhang', packageName: 'test.jizhang',
      version: '1.0', buildNumber: '1', buildSignature: '');
    const link = '/groups?offset=20&search=lunch';
    tester.binding.platformDispatcher.defaultRouteNameTestValue = link;
    addTearDown(tester.binding.platformDispatcher.clearDefaultRouteNameTestValue);
    final session = _session((request) async {
      if (request.url.path.endsWith('/auth/session')) return _cookie();
      if (request.url.path.endsWith('/currencies')) {
        return _json([{'code': 'USD', 'name': 'US Dollar', 'minorUnits': 2}]);
      }
      return _json({'items': [], 'pageInfo': {
        'offset': 0, 'limit': 20, 'total': 0, 'hasNext': false, 'hasPrev': false,
      }});
    });
    await session.restoreBrowserSession();
    await tester.pumpWidget(JizhangApp(repository: session.repository, session: session));
    expect(find.text('Sign in'), findsNothing);
    await tester.pumpAndSettle();
    final router = GoRouter.of(tester.element(find.text('Create group')));
    expect(router.routeInformationProvider.value.uri.toString(), link);
    expect(find.text('Sign in'), findsNothing);
    await tester.pumpWidget(const SizedBox.shrink());
  });

  test('OIDC registration continuation waits for its cookie exchange', () async {
    final browser = _Browser();
    final exchange = Completer<http.Response>();
    final started = Completer<void>();
    final session = _session((request) async {
      if (request.url.path.endsWith('/oidc/exchange')) {
        return _json({'status': 'registration_required', 'continuationToken': 'continuation',
          'canRegister': true, 'profile': {'username': 'alice', 'displayName': 'Alice',
            'email': 'alice@example.test', 'emailVerified': true}});
      }
      if (request.url.path.endsWith('/oidc/register')) return _bearer();
      expect(request.url.path, '/api/auth/session');
      started.complete();
      return exchange.future;
    }, authBrowser: browser);
    final flow = AuthFlowController(session: session);
    addTearDown(flow.dispose);
    browser.proof = {'flowId': 'flow-id', 'browserVerifier': List.filled(43, 'v').join(),
      'returnTo': '/groups', 'purpose': 'login', 'createdAt': DateTime.now().toUtc().toIso8601String()};
    await flow.handleCallback(Uri.parse('/auth/oidc/callback?flow=flow-id&code=code'));
    expect(flow.hasContinuation, isTrue);
    final registration = flow.register(username: 'alice', displayName: 'Alice', email: 'alice@example.test');
    await started.future;
    expect(flow.pending, isTrue);
    expect(session.isAuthenticated, isFalse);
    exchange.complete(_cookie());
    expect(await registration, '/groups');
    expect(flow.hasContinuation, isFalse);
    expect(flow.pending, isFalse);
    expect(session.csrfToken, 'csrf-alice');
    expect(session.accessToken, isNull);
  });

  test('a cookie exchange error does not accept or retain its bearer', () async {
    final session = _session((request) async => request.url.path.endsWith('/auth/login')
      ? _bearer() : http.Response('Session exchange unavailable', 503));
    await session.login('alice', 'password');
    expect(session.status, SessionStatus.error);
    expect(session.message, 'Session exchange unavailable');
    expect(session.isAuthenticated, isFalse);
    expect(session.accessToken, isNull);
    expect(session.csrfToken, isNull);
  });
}
