# Test that the blank lines before a sub or a package are the same when the
# keyword 'sub' or 'package' is on the line before the name, as in
#    package    # hide from PAUSE
#      Foo;
# A first run joined the keyword and the name without the blank line, and
# a second run added it.
use strict;
use warnings;
use Test::More;
use Perl::Tidy;

plan tests => 4;

sub run_perltidy {
    my ($source) = @_;
    my $output;
    my $stderr_string;
    my $errorfile_string;
    Perl::Tidy::perltidy(
        argv        => '-npro',
        source      => \$source,
        destination => \$output,
        stderr      => \$stderr_string,
        errorfile   => \$errorfile_string,
    );
    return $output;
}

my $source = <<'EOS';
my $x = 1;
sub
  foo {
    return 1;
}
my $y = 2;
package
  Foo;
my $z = 3;
EOS

my $expect = <<'EOS';
my $x = 1;

sub foo {
    return 1;
}
my $y = 2;

package Foo;
my $z = 3;
EOS

my $output = run_perltidy($source);
is( $output,               $expect, 'keyword on the line before the name' );
is( run_perltidy($output), $expect, 'a second run changes nothing' );

$source = <<'EOS';
my $x = 1;
package    # hide from PAUSE
  Foo;
my $y = 2;
EOS

$expect = <<'EOS';
my $x = 1;

package    # hide from PAUSE
  Foo;
my $y = 2;
EOS

$output = run_perltidy($source);
is( $output,               $expect, 'package name after a comment' );
is( run_perltidy($output), $expect, 'a second run changes nothing' );
