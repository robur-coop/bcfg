  $ export BCFG_UTF_8=false
  $ bcfg validate services.cfg

Selecting directives.

  $ bcfg query default services.cfg
  default www.example.org
  $ bcfg query 'default[0]' services.cfg
  www.example.org
  $ bcfg query 'group.member' services.cfg
  member www.example.org
  member git.example.org
  $ bcfg query 'group.member[0]' services.cfg
  www.example.org
  git.example.org
  $ bcfg query 'group.group.member[0]' services.cfg
  static.example.org
  $ bcfg query 'service.listen[0]' services.cfg
  80
  443
  22
  80
  $ bcfg query 'service.upstream.*' services.cfg
  kind tcp
  host 10.0.0.2
  port 8080
  kind unix
  path /run/git.sock
  kind tcp
  host 10.0.0.3
  port 8081
  $ bcfg query 'service.tls.certificate[0]' services.cfg
  /etc/ssl/www.example.org.pem
  $ bcfg query '*' services.cfg | head -n 3
  default www.example.org
  service www.example.org public {
    memory 128

Filtering on parameters.

  $ bcfg query 'service(public).listen[0]' services.cfg
  80
  443
  80
  $ bcfg query 'service(^public).listen[0]' services.cfg
  22
  $ bcfg query 'service(!public).listen[0]' services.cfg
  80
  443
  22
  80
  $ bcfg query 'service(internal|public).listen[0]' services.cfg
  80
  443
  22
  80
  $ bcfg query 'service(|,internal,public).listen[0]' services.cfg
  80
  443
  22
  80
  $ bcfg query "service(&,!internal,'www.example.org').listen[0]" services.cfg
  80
  443
  $ bcfg query "service('www.example.org').tls.certificate[0]" services.cfg
  /etc/ssl/www.example.org.pem
  $ bcfg query 'service(public)(:^tls).listen[0]' services.cfg
  80

Filtering on children.

  $ bcfg query 'service(:tls).listen[0]' services.cfg
  80
  443
  $ bcfg query 'service(:^tls).listen[0]' services.cfg
  22
  80
  $ bcfg query 'service(:^tls)[0]' services.cfg
  git.example.org {
    memory 256
    weight 1.
    log info
    listen 22
    upstream {
      kind unix
      path /run/git.sock
    }
  }
  static.example.org {
    memory 64
    weight 0.5
    log quiet
    listen 80
    upstream {
      kind tcp
      host 10.0.0.3
      port 8081
    }
  }

Filtering on names.

  $ bcfg query '(&,!service,!group)' services.cfg
  default www.example.org
  $ bcfg query '(*)[0]' services.cfg | head -n 1
  www.example.org

Substitutions.

  $ bcfg query 'service(@(default[0])).listen[0]' services.cfg
  80
  443
  $ bcfg query 'service(@(group.group.member[0])).upstream.port[0]' services.cfg
  8081
  $ bcfg query 'service(!@(group.member[0]))[0]' services.cfg
  www.example.org {
    memory 128
    weight 1.5
    log debug
    listen 80
    listen 443
    upstream {
      kind tcp
      host 10.0.0.2
      port 8080
    }
    tls {
      certificate /etc/ssl/www.example.org.pem
      key /etc/ssl/www.example.org.key
    }
  }
  git.example.org {
    memory 256
    weight 1.
    log info
    listen 22
    upstream {
      kind unix
      path /run/git.sock
    }
  }
  static.example.org {
    memory 64
    weight 0.5
    log quiet
    listen 80
    upstream {
      kind tcp
      host 10.0.0.3
      port 8081
    }
  }

Reading from the standard input.

  $ bcfg query 'service.upstream.port[0]' - < services.cfg
  8080
  8081

Producing JSON.

  $ bcfg query -o json 'service(:tls)' services.cfg
  {
    "service": {
      "$params": [
        "www.example.org",
        "public"
      ],
      "memory": "128",
      "weight": "1.5",
      "log": "debug",
      "listen": [
        "80",
        "443"
      ],
      "upstream": {
        "kind": "tcp",
        "host": "10.0.0.2",
        "port": "8080"
      },
      "tls": {
        "certificate": "/etc/ssl/www.example.org.pem",
        "key": "/etc/ssl/www.example.org.key"
      }
    }
  }
  $ bcfg query -o json 'group' services.cfg
  {
    "group": {
      "$params": "production",
      "member": [
        "www.example.org",
        "git.example.org"
      ],
      "group": {
        "$params": "staging",
        "member": "static.example.org"
      }
    }
  }

Errors.

  $ bcfg query 'service(www.example.org)' services.cfg
  bcfg: Invalid query: "service(www.example.org)"
  [124]
  $ bcfg query 'service[eight]' services.cfg
  bcfg: Invalid index "eight" in the query
  [124]
  $ bcfg query "service('www" services.cfg
  bcfg: Unterminated quote in the query: "service('www"
  [124]

Decoding and encoding the same file with bcfgt.

  $ ../example/services.exe services.cfg
  www.example.org (public)
    memory:   134217728 byte(s)
    weight:   1.50
    log:      debug
    listen:   80, 443
    upstream: tcp://10.0.0.2:8080
    tls:      /etc/ssl/www.example.org.pem
  git.example.org (internal)
    memory:   268435456 byte(s)
    weight:   1.00
    log:      info
    listen:   22
    upstream: unix:///run/git.sock
  static.example.org (public)
    memory:   67108864 byte(s)
    weight:   0.50
    log:      quiet
    listen:   80
    upstream: tcp://10.0.0.3:8081
  group production
    www.example.org
    git.example.org
    group staging
      static.example.org
  
  service mirror.example.org public {
    memory 64
    weight 0.25
    log info
    listen 80
    upstream {
      kind unix
      path /run/mirror.sock
    }
  }
