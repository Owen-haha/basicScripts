#!/usr/bin/perl -w
use strict;
die "Usage: perl $0 [file_num] [old_file] [new_file_prefix]\n" unless (@ARGV == 3);
my $num = 0;
open IN,$ARGV[1] || die $!;
while(<IN>) {
    chomp;
    next if (/^\s+$/);
    $num++;
}
close IN;
print STDERR "The total lines of file $ARGV[1] is:\t$num\n";
my $file_num = sprintf("%1.0f",$num / $ARGV[0]);
print STDERR "The splited file_num is:\t$file_num\n";
open IN,$ARGV[1] || die $!;
#open OUT,"> $ARGV[2]" || die $!;
my $flag = 1;
open OUT,"> $ARGV[2]_$flag" || die $!;
my $count = 0;
while(<IN>) {
    chomp;
	next if (/^\s+$/);
    $count++;
    if($count > $file_num && $flag < $ARGV[0]) {
        close OUT;
        $flag++;
        open OUT,"> $ARGV[2]_$flag" || die $!;
        $count = 1;
    }
    print OUT "$_\n";
}
close IN;
