# Test that 'class' is seen as a class declaration when the class name is
# on a later line, as in
#    class    # hide from PAUSE
#      Foo;
# It was read as a bareword, so the closing side comment of --csc was
# '## end Foo' at the first run and '## end package Foo' at the next one,
# when the name had been joined to the keyword, and the blank line before
# a package was only added at the next run.  The calls and subs after the
# declaration were also not in the class for --warn-mismatched-args.
# Old uses of 'class' as a sub or a hash key are still barewords.
use strict;
use warnings;
use Test::More;
use Perl::Tidy;

plan tests => 4;

sub tidy {
    my ( $source, @args ) = @_;
    my $output;
    my $stderr_string;
    my $errorfile_string;
    Perl::Tidy::perltidy(
        argv        => [ '-npro', @args ],
        source      => \$source,
        destination => \$output,
        stderr      => \$stderr_string,
        errorfile   => \$errorfile_string,
    );
    return ( $output, $errorfile_string );
}

my $source = <<'EOS';
use v5.38;
use experimental 'class';
class
  Wye {
    method o { return 1 }
    method p { return 2 }
}
EOS

my $expect = <<'EOS';
use v5.38;
use experimental 'class';

class Wye {
    method o { return 1 }
    method p { return 2 }
} ## end package Wye
EOS

my ($output) = tidy( $source, '-csc', '-csci=0' );
is( $output, $expect, '-csc: name on the next line' );

($output) = tidy( $output, '-csc', '-csci=0' );
is( $output, $expect, '-csc: second run' );

$source = <<'EOS';
use v5.38;
use experimental 'class';
sub two { my ( $x, $y ) = @_; return $x . $y }
class    # hide from PAUSE
  Foo;
sub two { my ( $x, $y ) = @_; return $x . $y }
package main;
my $r = Foo::two( 1, 2, 3 );
EOS

$expect = <<'EOS';
6:o:two:2:3:3: excess args passed at line 8
EOS

my ( $output_uu, $errors ) = tidy( $source, '-wma' );
if ( !defined($errors) ) { $errors = q{} }
my @lines = grep { /^\d+:/ } split /\n/, $errors;
is( join( q{}, map { "$_\n" } @lines ), $expect, '-wma: class Foo' );

# Old uses of 'class': a sub call and a hash key
$source = <<'EOS';
my $x = class    # a comment
  ($x);
my %h = (
    class        # a comment
      => 1,
);
EOS

($output) = tidy($source);
is( $output, $source, 'class as a sub and as a hash key' );
