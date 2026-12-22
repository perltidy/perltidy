# Test that the arguments of an attribute which continue on other lines
# are not changed.  Perl gives their text as is to the attribute handler,
# so the leading and trailing spaces and tabs of these lines must be kept,
# whatever the indentation and line length options.  A second run must not
# change the output.
use strict;
use warnings;
use Test::More;
use Perl::Tidy;

# The trailing spaces (\x20) and the tabs (\t) are written with escapes, so
# that they cannot be lost by an editor
my $source = <<"EOS";
package P;
sub f :Help(Usage:\x20\x20\x20
      f FILE
\tmore) { 1 }
my \$x :Tag(a
  b) = 1;
EOS

my @cases = (
    {
        name   => 'default',
        params => [],
        expect => <<"EOS",
package P;

sub f : Help(Usage:\x20\x20\x20
      f FILE
\tmore) { 1 }
my \$x : Tag(a
  b) = 1;
EOS
    },
    {
        name   => 'short lines',
        params => ['-l=12'],
        expect => <<"EOS",
package P;

sub f :
Help(Usage:\x20\x20\x20
      f FILE
\tmore) { 1 }
my \$x :
  Tag(a
  b) = 1;
EOS
    },
    {
        name   => 'extrude',
        params => ['--extrude'],
        expect => <<"EOS",
package P
;
sub f
:
Help(Usage:\x20\x20\x20
      f FILE
\tmore)
{
1
}
my\$x
:
Tag(a
  b)
=
1
;
EOS
    },
    {
        name   => 'mangle',
        params => ['-mangle'],
        expect => <<"EOS",
package P;
sub f:Help(Usage:\x20\x20\x20
      f FILE
\tmore){1}my\$x:Tag(a
  b)=1;
EOS
    },
);

plan tests => 2 * @cases + 1;

sub tidy {
    my ( $input, @params ) = @_;
    my $output;
    my $stderr_string;
    my $errorfile_string;
    Perl::Tidy::perltidy(
        argv        => [ '-npro', @params ],
        source      => \$input,
        destination => \$output,
        stderr      => \$stderr_string,
        errorfile   => \$errorfile_string,
    );
    return $output . ( $errorfile_string || q{} );
} ## end sub tidy

foreach my $case (@cases) {
    my @params = @{ $case->{params} };
    my $first  = tidy( $source, @params );
    my $second = tidy( $first,  @params );
    is( $first,  $case->{expect}, "$case->{name}: first run" );
    is( $second, $case->{expect}, "$case->{name}: second run" );
}

# A class VERSION may follow the arguments
my $class = "class Foo : isa(Bar\n      2.345) 1.345 { my \$x = 1; }\n";
is( tidy($class), $class, 'class VERSION after the arguments' );
