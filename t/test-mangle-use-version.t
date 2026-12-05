# Test that --mangle keeps the space after the version number in
# 'use Module VERSION LIST'.  Perl only takes the number as a version if a
# space, ';', '{' or '}' follows it: 'use Foo 0.97-setup' is a subtraction,
# and 'use Foo 1.2"bar"' a syntax error.
use strict;
use warnings;
use Test::More;
use Perl::Tidy;

plan tests => 1;

my $source = <<'EOS';
use Foo 0.97 -setup => { exports => ["bar"] };
use Foo 1.2 +bar => 1;
use Foo 1.2 "bar";
use Foo 1.2 $bar;
use Foo v1.2.3 -bar;
no Foo 1.2 -bar;
use Foo 0.97
  -setup => {};
my $x = 1 - 2;
EOS

my $expect = <<'EOS';
use Foo 0.97 -setup=>{exports=>["bar"]};
use Foo 1.2 +bar=>1;
use Foo 1.2 "bar";
use Foo 1.2 $bar;
use Foo v1.2.3 -bar;
no Foo 1.2 -bar;
use Foo 0.97 -setup=>{};
my$x=1-2;
EOS

my $output;
my $stderr_string;
Perl::Tidy::perltidy(
    argv        => [ '-npro', '--mangle' ],
    source      => \$source,
    destination => \$output,
    stderr      => \$stderr_string,
);
is( $output, $expect, '--mangle keeps the space after a use version' );
