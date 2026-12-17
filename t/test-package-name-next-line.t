# Test that --warn-mismatched-args finds the package of a sub when the
# package name is on the line after the keyword 'package', as in
#    package    # hide from PAUSE
#      Foo;
# So the call 'Foo::two( 1, 2, 3 )', which passes too many args, is
# reported.
use strict;
use warnings;
use Test::More;
use Perl::Tidy;

my $source = <<'EOS';
package    # hide from PAUSE
  Foo;
sub two { my ( $x, $y ) = @_; return $x . $y }
package main;
my $r = Foo::two( 1, 2, 3 );
EOS

my $expect = <<'EOS';
3:o:two:2:3:3: excess args passed at line 5
EOS

plan tests => 1;

my $output;
my $stderr_string;
my $errorfile_string;
Perl::Tidy::perltidy(
    argv        => [ '-npro', '-wma' ],
    source      => \$source,
    destination => \$output,
    stderr      => \$stderr_string,
    errorfile   => \$errorfile_string,
);

# Keep the lines of the reports
my $errors = defined($errorfile_string) ? $errorfile_string : q{};
my @lines  = grep { /^\d+:/ } split /\n/, $errors;
my $report = join( q{}, map { "$_\n" } @lines );
is( $report, $expect, '-wma: package name on the next line' );
