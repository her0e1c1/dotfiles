<?php

// Adminer logs in without a password, so it serves only a loopback Host. A DNS rebinding page
// reaches the loopback port with its own host name in the Host header and gets 403.
$host = parse_url('http://' . ($_SERVER['HTTP_HOST'] ?? ''), PHP_URL_HOST);
if (!in_array($host, array('127.0.0.1', 'localhost'), true)) {
    http_response_code(403);
    exit;
}

// Without these, Adminer would only report a failed login.
foreach (array('MYSQL_USER', 'MYSQL_PWD') as $key) {
    if ((string) getenv($key) === '') {
        http_response_code(500);
        header('Content-Type: text/plain');
        exit(strtolower($key) . " is required in the target file, ~/.config/gcp/<target>.toml. Set it and run 'gcp sql-adminer' again.\n");
    }
}

function adminer_object() {
    class AdminerSoftware extends \Adminer\Adminer {
        public function credentials() {
            $host = getenv('MYSQL_HOST') ?: '';
            $port = getenv('MYSQL_PORT') ?: '';

            return array(
                $host . ($host && $port ? ':' . $port : ''),
                getenv('MYSQL_USER') ?: '',
                getenv('MYSQL_PWD') ?: '',
            );
        }

        // Only the MySQL driver ("server") uses the credentials above. Any other driver, SQLite
        // in particular, would open files in the container without a password.
        public function login($login, $password) {
            return \Adminer\DRIVER === 'server';
        }
    }

    return new AdminerSoftware;
}

include '../adminer.php';
