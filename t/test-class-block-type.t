# Test that 'package' and 'class' can be used in lists of block types, and
# that they select different blocks.  See git #331.
#  - they were accepted but never matched a block, whose type has the name
#    after the keyword, as in 'package Zed';
#  - a class block had the type 'package NAME', so its closing side comment
#    was '## end package Wye'.
use strict;
use warnings;
use Test::More;
use Perl::Tidy;

plan tests => 6;

my $source = <<'EOS';
class Wye 1.2 : isa(Vee) {
    method o { return 1 }
}

package Zed {
    sub q {
        return 1;
    }
}
EOS

# Format the source and return the lines matching the given pattern
sub tidy {
    my ( $pattern, @args ) = @_;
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
    return join q{}, grep { /$pattern/ } split /^/, $output;
}

my @csc = ( '## end (class|package)', '-csc', '-csci=0' );
my $wye = "} ## end class Wye\n";
my $zed = "} ## end package Zed\n";
is( tidy(@csc), $wye . $zed, '-csc: the comments have the keyword' );
is( tidy( @csc, '-cscl=class' ),    $wye, '-cscl=class' );
is( tidy( @csc, '-cscl=package' ),  $zed, '-cscl=package' );
is( tidy( @csc, '-cscxl=class' ),   $zed, '-cscxl=class' );
is( tidy( @csc, '-cscxl=package' ), $wye, '-cscxl=package' );

# A list with these words is not a list of all block types: '-bl' does not
# move the braces of subs
is( tidy( '^\s*\{', '-bl', '-bll=package class' ),
    "{\n{\n", '-bl -bll: the braces of both, but not of subs' );
